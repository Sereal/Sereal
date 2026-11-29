/* Must be defined before including Perl header files or we slow down by 2x! */
#define PERL_NO_GET_CONTEXT

#ifdef __cplusplus
extern "C" {
#endif
#include "EXTERN.h"
#include "perl.h"
#include "XSUB.h"
#include "ppport.h"
#ifdef __cplusplus
}
#endif

#include <stdlib.h>

/*#define SRL_SPLITTER_TRACE(msg, args...) warn((msg), args) */
#define SRL_SPLITTER_TRACE(msg, args...)

#if !defined(HAVE_CSNAPPY)
# include "snappy/csnappy_decompress.c"
#endif

#include "srl_splitter.h"
#include "srl_common.h"
#include "srl_inline.h"
#include "srl_protocol.h"
#include "ptable.h"
#include "srl_reader.h"
#include "srl_reader_error.h"
#include "srl_reader_varint.h"
#include "srl_reader_checksum.h"
#include "srl_reader_header.h"
#include "srl_reader_skip.h"
#include "srl_buffer.h"
#include "srl_compress.h"

#define DEFAULT_MAX_RECUR_DEPTH 10000
#define SRL_SPLITTER_STACK_PREALLOCATE 1024
#define SRL_SPLITTER_CHUNK_PREALLOCATE_MAX (1 << 20)

/* Payload width of the SHORT_BINARY '__$CNT__' header placeholder. */
#define SRL_HEADER_COUNT_PAYLOAD_LENGTH 8

/* Defaults matching Sereal::Encoder */
#define DEFAULT_ZLIB_LEVEL MZ_DEFAULT_COMPRESSION
#define DEFAULT_ZSTD_LEVEL 3

#define SRL_SPLITTER_BUF(splitter) (&(splitter)->buf)

/* predeclare all our subs so we have one definitive authority for their signatures */
SRL_STATIC_INLINE int srl_splitter_parse(pTHX_ srl_splitter_t *splitter);
SRL_STATIC_INLINE void srl_splitter_read_tag(pTHX_ srl_splitter_t *splitter, U8 tag);
SRL_STATIC_INLINE void srl_splitter_read_string(pTHX_ srl_splitter_t *splitter, const U8 *tag_pos, UV len, int is_utf8);
SRL_STATIC_INLINE void srl_splitter_read_refp(pTHX_ srl_splitter_t *splitter);
SRL_STATIC_INLINE void srl_splitter_read_objectv(pTHX_ srl_splitter_t *splitter, int is_freeze);
SRL_STATIC_INLINE void srl_splitter_read_copy(pTHX_ srl_splitter_t *splitter);
SRL_STATIC_INLINE void srl_splitter_read_alias(pTHX_ srl_splitter_t *splitter);
SRL_STATIC_INLINE int srl_splitter_flush(pTHX_ srl_splitter_t *splitter, const U8 *end_pos, const U8 *next_start_pos);

/* status stack */

SRL_STATIC_INLINE void
srl_splitter_push(pTHX_ srl_splitter_t *splitter, UV val)
{
    srl_stack_push_val(&splitter->status_stack, val);
}

SRL_STATIC_INLINE UV
srl_splitter_pop(pTHX_ srl_splitter_t *splitter)
{
    UV val = srl_stack_peek_nocheck(aTHX_ &splitter->status_stack);
    srl_stack_pop_nocheck(&splitter->status_stack);
    return val;
}

/* Keep pending siblings in one repeat frame regardless of container size. */
SRL_STATIC_INLINE void
srl_splitter_repeat(pTHX_ srl_splitter_t *splitter, UV n, UV kind)
{
    if (n) {
        if (n == 1 && kind == ST_REPEAT_VALUES) {
            srl_splitter_push(aTHX_ splitter, ST_VALUE);
        } else {
            srl_splitter_push(aTHX_ splitter, n);
            srl_splitter_push(aTHX_ splitter, kind);
        }
    }
}

/* Every value is at least one byte long. */
SRL_STATIC_INLINE void
srl_splitter_push_values(pTHX_ srl_splitter_t *splitter, UV n)
{
    if (expect_false(n > (UV)SRL_RDR_SPACE_LEFT(SRL_SPLITTER_BUF(splitter))))
        SRL_RDR_ERRORf1(SRL_SPLITTER_BUF(splitter),
                        "Corrupted packet. Count %"UVuf" exceeds the remaining input", n);
    srl_splitter_repeat(aTHX_ splitter, n, ST_REPEAT_VALUES);
}

/* enter a nested value: undone by the ST_DEEPNESS_UP pushed here */
SRL_STATIC_INLINE void
srl_splitter_deeper(pTHX_ srl_splitter_t *splitter)
{
    if (expect_false(++splitter->deepness > splitter->max_recursion_depth))
        SRL_RDR_ERRORf1(SRL_SPLITTER_BUF(splitter),
                        "Reached recursion limit (%"UVuf") during splitting", splitter->max_recursion_depth);
    srl_splitter_push(aTHX_ splitter, ST_DEEPNESS_UP);
    if (splitter->track_end_offset) {
        srl_splitter_push(aTHX_ splitter, splitter->track_end_offset);
        srl_splitter_push(aTHX_ splitter, ST_TRACKED_END);
        splitter->track_end_offset = 0;
    }
}

/* parse the value at a back-reference, then come back to the current position */
SRL_STATIC_INLINE void
srl_splitter_jump(pTHX_ srl_splitter_t *splitter, UV offset)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    srl_splitter_push(aTHX_ splitter, (UV)(buf->pos - buf->start));
    srl_splitter_push(aTHX_ splitter, ST_ABSOLUTE_JUMP);
    srl_splitter_push(aTHX_ splitter, ST_VALUE);
    buf->pos = buf->body_pos + offset;
    splitter->chunk_iter_start = buf->pos;
}

/* the tag, without its track bit, at a back-reference that
 * srl_read_varint_uv_offset() has checked */
#define SRL_SPLITTER_TARGET_TAG(buf, offset) (*((buf)->body_pos + (offset)) & ~SRL_HDR_TRACK_FLAG)
#define SRL_SPLITTER_TARGET_IS_TRACKED(buf, offset) (*((buf)->body_pos + (offset)) & SRL_HDR_TRACK_FLAG)
#define SRL_SPLITTER_IS_STRING_TAG(tag) \
    ((tag) >= SRL_HDR_SHORT_BINARY_LOW || (tag) == SRL_HDR_BINARY || (tag) == SRL_HDR_STR_UTF8)

/* chunk output */

SRL_STATIC_INLINE void
srl_splitter_cat(pTHX_ srl_splitter_t *splitter, const U8 *str, UV len)
{
    srl_buf_cat_str(&splitter->chunk, (const char *)str, len);
    splitter->chunk_size += len;
}

SRL_STATIC_INLINE void
srl_splitter_cat_varint(pTHX_ srl_splitter_t *splitter, U8 tag, UV value)
{
    const STRLEN before = BUF_POS_OFS(&splitter->chunk);
    srl_buf_cat_varint(aTHX_ &splitter->chunk, (char)tag, value);
    splitter->chunk_size += BUF_POS_OFS(&splitter->chunk) - before;
}

/* the offset, from the chunk body's point of view, that the input byte at
 * pos will have once it is copied into the chunk */
SRL_STATIC_INLINE UV
srl_splitter_chunk_offset(srl_splitter_t *splitter, const U8 *pos)
{
    return (UV)BODY_POS_OFS(&splitter->chunk) + (UV)(pos - splitter->chunk_iter_start);
}

/* Copy the input from chunk_iter_start up to end_pos (default: the current
 * position) into the chunk, then continue copying from next_start_pos
 * (default: the current position). Returns true if anything was copied. */
SRL_STATIC_INLINE int
srl_splitter_flush(pTHX_ srl_splitter_t *splitter, const U8 *end_pos, const U8 *next_start_pos)
{
    int flushed = 0;
    if (end_pos == NULL)
        end_pos = splitter->buf.pos;
    if (next_start_pos == NULL)
        next_start_pos = splitter->buf.pos;
    if (end_pos > splitter->chunk_iter_start) {
        srl_splitter_cat(aTHX_ splitter, splitter->chunk_iter_start, (UV)(end_pos - splitter->chunk_iter_start));
        flushed = 1;
    }
    splitter->chunk_iter_start = next_start_pos;
    return flushed;
}

/* construction and destruction */

SRL_STATIC_INLINE void
srl_splitter_read_options(pTHX_ srl_splitter_t *splitter, HV *opt)
{
    SV **svp;

    svp = hv_fetchs(opt, "chunk_size", 0);
    if (svp && SvOK(*svp))
        splitter->size_limit = SvUV(*svp);

    svp = hv_fetchs(opt, "max_recursion_depth", 0);
    splitter->max_recursion_depth = (svp && SvOK(*svp)) ? SvUV(*svp) : DEFAULT_MAX_RECUR_DEPTH;

    /* See also Splitter.pm's constants */
    svp = hv_fetchs(opt, "compress", 0);
    if (svp && SvOK(*svp)) {
        switch (SvIV(*svp)) {
            case 0: break;
            case 1: splitter->compress_flags = SRL_F_COMPRESS_SNAPPY_INCREMENTAL; break;
            case 2: splitter->compress_flags = SRL_F_COMPRESS_ZLIB; break;
            case 3: splitter->compress_flags = SRL_F_COMPRESS_ZSTD; break;
            default: croak("Invalid value for the 'compress' option");
        }
    }

    svp = hv_fetchs(opt, "compress_level", 0);
    if (svp && SvOK(*svp))
        splitter->compress_level = (int)SvIV(*svp);
    else
        splitter->compress_level = splitter->compress_flags == SRL_F_COMPRESS_ZSTD
                                 ? DEFAULT_ZSTD_LEVEL : DEFAULT_ZLIB_LEVEL;

    splitter->header_count_idx = -1;
    svp = hv_fetchs(opt, "header_data_template", 0);
    if (svp && SvOK(*svp)) {
        splitter->header_sv = newSVsv(*svp);
        splitter->header_str = SvPVbyte(splitter->header_sv, splitter->header_len);

        svp = hv_fetchs(opt, "header_count_idx", 0);
        if (svp && SvOK(*svp)) {
            splitter->header_count_idx = SvIV(*svp);
            if (splitter->header_count_idx < 1
                || (STRLEN)splitter->header_count_idx + SRL_HEADER_COUNT_PAYLOAD_LENGTH > splitter->header_len)
            {
                croak("header_count_idx is outside header_data_template");
            }
        }
    }
}

/* Locate a literal count placeholder in a value slot in the user header.
 * Keys, class names, regex fields and string payloads must remain intact.
 * Back-references contain no inline children, so no offset jumps are needed. */
static void
srl_splitter_find_header_count(pTHX_ srl_splitter_t *splitter, U8 version)
{
    srl_reader_buffer_t reader = {0};
    srl_reader_buffer_t *buf = &reader;
    UV len;
    if (!splitter->header_len || splitter->header_count_idx >= 0)
        return;
    buf->start = buf->pos = (const U8 *)splitter->header_str;
    buf->end = buf->start + splitter->header_len;
    len = srl_read_varint_uv_length(aTHX_ buf, " while reading header template");
    if (len != (UV)SRL_RDR_SPACE_LEFT(buf))
        SRL_RDR_ERROR(buf, "Invalid header template length");
    if (!len || !(*buf->pos++ & 1))
        return;
    buf->body_pos = buf->pos - 1;
    buf->body_start = buf->pos;
    srl_splitter_push(aTHX_ splitter, ST_VALUE);
    while (!srl_stack_empty(&splitter->status_stack)) {
        UV role = srl_splitter_pop(aTHX_ splitter);
        U8 tag;
        UV count = 0;
        int hash = 0;
        if (role == ST_REPEAT_VALUES || role == ST_HEADER_PAIRS) {
            UV remaining = srl_splitter_pop(aTHX_ splitter) - 1;
            srl_splitter_repeat(aTHX_ splitter, remaining, role);
            if (role == ST_HEADER_PAIRS) {
                srl_splitter_push(aTHX_ splitter, ST_VALUE);
                role = ST_HEADER_STRING;
            } else {
                role = ST_VALUE;
            }
        }
        SRL_RDR_ASSERT_SPACE(buf, 1, " while reading header template tag");
        tag = *buf->pos++ & ~SRL_HDR_TRACK_FLAG;
        if (tag == SRL_HDR_SHORT_BINARY_LOW + 8 && role == ST_VALUE
            && splitter->header_count_idx < 0 && SRL_RDR_SPACE_LEFT(buf) >= 8
            && memEQ((const char *)buf->pos, "__$CNT__", 8)) {
            splitter->header_count_idx = buf->pos - buf->start;
        }
        if (srl_reader_skip_scalar(aTHX_ buf, tag, version, 1))
            continue;
        if (tag >= SRL_HDR_HASHREF_LOW && tag <= SRL_HDR_HASHREF_HIGH) {
            hash = 1;
            count = tag & SRL_MASK_HASHREF_COUNT;
        } else if (tag >= SRL_HDR_ARRAYREF_LOW && tag <= SRL_HDR_ARRAYREF_HIGH) {
            count = tag & SRL_MASK_ARRAYREF_COUNT;
        } else {
            switch (tag) {
                case SRL_HDR_HASH:
                case SRL_HDR_ARRAY:
                    hash = tag == SRL_HDR_HASH;
                    count = srl_read_varint_uv_count(aTHX_ buf, " while reading header container");
                    break;
                case SRL_HDR_OBJECT:
                case SRL_HDR_OBJECT_FREEZE:
                    srl_splitter_push(aTHX_ splitter, ST_VALUE);
                    srl_splitter_push(aTHX_ splitter, ST_HEADER_STRING);
                    continue;
                case SRL_HDR_REGEXP:
                    srl_splitter_push(aTHX_ splitter, ST_HEADER_STRING);
                    srl_splitter_push(aTHX_ splitter, ST_HEADER_STRING);
                    continue;
                case SRL_HDR_OBJECTV:
                case SRL_HDR_OBJECTV_FREEZE:
                    (void)srl_read_varint_uv_offset(aTHX_ buf, " while reading header object class");
                    /* FALLTHROUGH */
                case SRL_HDR_REFN:
                case SRL_HDR_WEAKEN:
                case SRL_HDR_PAD:
                    srl_splitter_push(aTHX_ splitter, role);
                    continue;
                case SRL_HDR_REFP:
                case SRL_HDR_COPY:
                case SRL_HDR_ALIAS: {
                    UV offset = srl_read_varint_uv_offset(aTHX_ buf, " while reading header reference");
                    if (role == ST_HEADER_STRING && splitter->header_count_idx > 0
                        && buf->body_pos + offset == buf->start + splitter->header_count_idx - 1)
                        SRL_RDR_ERROR(buf, "Header template uses the count placeholder as a string reference");
                    continue;
                }
                default:
                    SRL_RDR_ERROR_UNIMPLEMENTED(buf, tag, SRL_TAG_NAME(tag));
            }
        }
        if (count > (UV)SRL_RDR_SPACE_LEFT(buf) / (hash ? 2 : 1))
            SRL_RDR_ERROR(buf, "Header container count exceeds remaining input");
        srl_splitter_repeat(aTHX_ splitter, count, hash ? ST_HEADER_PAIRS : ST_REPEAT_VALUES);
    }
}

static U8
srl_splitter_top_tag(pTHX_ srl_reader_buffer_t *buf, bool *tracked)
{
    U8 tag;
    do {
        SRL_RDR_ASSERT_SPACE(buf, 1, " while reading the top level tag");
        tag = *buf->pos++;
        if (tag & SRL_HDR_TRACK_FLAG) *tracked = 1;
        tag &= ~SRL_HDR_TRACK_FLAG;
    } while (tag == SRL_HDR_PAD);
    return tag;
}

/* Open the input and position the parser on the first element of the top
 * level array, with one ST_VALUE per element on the status stack. */
SRL_STATIC_INLINE void
srl_splitter_open_input(pTHX_ srl_splitter_t *splitter, SV *input)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    SV *decompressed;
    STRLEN len;
    U8 tag;

    /* A copy of the input, so that the caller can't change it under our
     * feet; with copy-on-write this does not copy the string. */
    splitter->input_sv = newSVsv(input);
    buf->start = buf->pos = (srl_reader_char_ptr)SvPVbyte(splitter->input_sv, len);
    buf->end = buf->start + len;

    splitter->input_protocol_version = srl_reader_open_document(aTHX_ buf, &splitter->checksum,
                                                                 &decompressed, SRL_READER_MAX_PROTOCOL_VERSION);
    if (decompressed) {
        SvREFCNT_dec(splitter->input_sv);
        splitter->input_sv = SvREFCNT_inc(decompressed);
    }

    tag = srl_splitter_top_tag(aTHX_ buf, &splitter->root_tracked);
    splitter->root_ref_tag = (UV)SRL_RDR_BODY_POS_OFS(buf) - 1;
    if (tag >= SRL_HDR_ARRAYREF_LOW && tag <= SRL_HDR_ARRAYREF_HIGH) {
        splitter->input_nb_elts = tag & SRL_MASK_ARRAYREF_COUNT;
    } else if (tag == SRL_HDR_REFN) {
        tag = srl_splitter_top_tag(aTHX_ buf, &splitter->root_tracked);
        splitter->root_array_tag = (UV)SRL_RDR_BODY_POS_OFS(buf) - 1;
        if (tag != SRL_HDR_ARRAY)
            croak("first tag is REFN but next tag is not ARRAY");
        splitter->input_nb_elts = srl_read_varint_uv_count(aTHX_ buf, " while reading ARRAY");
    } else {
        croak("first tag is not an ArrayRef");
    }
    SRL_SPLITTER_TRACE(" * top level array of %"UVuf" elements", splitter->input_nb_elts);
    srl_splitter_find_header_count(aTHX_ splitter, splitter->input_protocol_version < 3 ? 3 : splitter->input_protocol_version);
    srl_splitter_push_values(aTHX_ splitter, splitter->input_nb_elts);
}

void
srl_destroy_splitter(pTHX_ srl_splitter_t *splitter)
{
    /* may be called on a partially built splitter */
    SvREFCNT_dec(splitter->input_sv);
    SvREFCNT_dec(splitter->header_sv);
    SvREFCNT_dec((SV *)splitter->dedupe_binary);
    SvREFCNT_dec((SV *)splitter->dedupe_utf8);
    if (splitter->offset_tbl)
        PTABLE_free(splitter->offset_tbl);
    if (splitter->object_for_referent)
        PTABLE_free(splitter->object_for_referent);
    if (splitter->object_for_reference)
        PTABLE_free(splitter->object_for_reference);
    if (splitter->keep_through)
        PTABLE_free(splitter->keep_through);
    if (splitter->weak_targets)
        PTABLE_free(splitter->weak_targets);
    if (splitter->tracked_end)
        PTABLE_free(splitter->tracked_end);
    if (splitter->status_stack.begin)
        srl_stack_deinit(aTHX_ &splitter->status_stack);
    if (splitter->chunk.start)
        srl_buf_free_buffer(aTHX_ &splitter->chunk);
    srl_destroy_snappy_workmem(aTHX_ splitter->snappy_workmem);
    Safefree(splitter);
}

/* Returns a new reference to a Sereal::Splitter object. The object exists
 * from the start, so that a croak while building it frees everything. */
SV *
srl_build_splitter_object(pTHX_ const char *class_name, HV *opt)
{
    srl_splitter_t *splitter;
    SV **svp;
    SV *input;
    SV *obj = sv_newmortal();

    svp = hv_fetchs(opt, "input", 0);
    if (!svp || !SvOK(*svp))
        croak("no input given");
    input = *svp;

    Newxz(splitter, 1, srl_splitter_t);
    sv_setref_pv(obj, class_name, (void *)splitter);

    splitter->pbuf = &splitter->buf;
    srl_checksum_config_from_hv(aTHX_ &splitter->checksum, opt);
    srl_splitter_read_options(aTHX_ splitter, opt);

    if (expect_false(srl_stack_init(aTHX_ &splitter->status_stack, SRL_SPLITTER_STACK_PREALLOCATE) != 0))
        croak("Out of memory");
    if (expect_false(srl_buf_init_buffer(aTHX_ &splitter->chunk,
                                         (splitter->size_limit < SRL_SPLITTER_CHUNK_PREALLOCATE_MAX
                                          ? splitter->size_limit : SRL_SPLITTER_CHUNK_PREALLOCATE_MAX) + 64) != 0))
        croak("Out of memory");
    splitter->offset_tbl = PTABLE_new();
    splitter->dedupe_binary = newHV();
    splitter->dedupe_utf8 = newHV();

    srl_splitter_open_input(aTHX_ splitter, input);

    /* now buf.pos is on the first array element */
    return SvREFCNT_inc(obj);
}

/* parsing */

static void
srl_splitter_store_offset(pTHX_ PTABLE_t **table, UV key, UV value)
{
    if (!*table) *table = PTABLE_new();
    PTABLE_store(*table, INT2PTR(void *, key), INT2PTR(void *, value));
}

/* The OBJECT wrapper blesses a referent. Its tracked reference slot may
 * also be reused independently, in which case the wrapper must be replayed. */
SRL_STATIC_INLINE void
srl_splitter_remember_object(pTHX_ srl_splitter_t *splitter, srl_reader_buffer_t buf, UV object)
{
    U8 tag;
    do {
        SRL_RDR_ASSERT_SPACE(&buf, 1, " while reading object reference");
        tag = *buf.pos;
        if (tag & SRL_HDR_TRACK_FLAG)
            srl_splitter_store_offset(aTHX_ &splitter->object_for_reference, SRL_RDR_BODY_POS_OFS(&buf), object);
        tag &= ~SRL_HDR_TRACK_FLAG;
        buf.pos++;
    } while (srl_reader_is_reference_prefix(tag));
    if (tag == SRL_HDR_REFP) {
        UV offset = srl_read_varint_uv_offset(aTHX_ &buf, " while reading object REFP");
        srl_splitter_store_offset(aTHX_ &splitter->object_for_referent, offset, object);
        srl_splitter_store_offset(aTHX_ &splitter->keep_through, offset, object);
    } else if (tag == SRL_HDR_REFN) {
        do {
            SRL_RDR_ASSERT_SPACE(&buf, 1, " while reading object referent");
            tag = *buf.pos;
            if (tag & SRL_HDR_TRACK_FLAG) {
                UV offset = (UV)SRL_RDR_BODY_POS_OFS(&buf);
                srl_splitter_store_offset(aTHX_ &splitter->object_for_referent, offset, object);
            }
            buf.pos++;
        } while ((tag & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_PAD);
    }
}

/* Scan on first seeing tracking. A later OBJECT can bless an earlier slot,
 * so the chunk containing that slot must reach the OBJECT. A later ALIAS
 * of the blessed slot must likewise stay with the reference that blesses
 * it. Offset entries arise only for objects and their affected slots.
 * Counting pending children stops at the first document's root boundary. */
static void
srl_splitter_index_objects(pTHX_ srl_splitter_t *splitter)
{
    srl_reader_buffer_t scan = splitter->buf;
    UV pending = 1;
    UV root_end = splitter->root_array_tag ? splitter->root_array_tag : splitter->root_ref_tag;
    int weak_reference = 0, weak_referent = 0;
    scan.pos = scan.body_start;
    while (pending) {
        srl_reader_buffer_t operand = scan;
        UV here = SRL_RDR_BODY_POS_OFS(&scan);
        U8 tag;
        UV children = srl_reader_scan_token(aTHX_ &scan, splitter->input_protocol_version, &tag);
        int object = tag == SRL_HDR_OBJECT || tag == SRL_HDR_OBJECTV
                  || tag == SRL_HDR_OBJECT_FREEZE || tag == SRL_HDR_OBJECTV_FREEZE;
        if (weak_referent) {
            if (*operand.pos & SRL_HDR_TRACK_FLAG)
                srl_splitter_store_offset(aTHX_ &splitter->weak_targets, here, 1);
            if (tag != SRL_HDR_PAD) weak_referent = 0;
        }
        --pending;
        if (children > (UV)SRL_RDR_SPACE_LEFT(&scan)
            || pending > (UV)SRL_RDR_SPACE_LEFT(&scan) - children)
            SRL_RDR_ERROR(&scan, "Container count exceeds the remaining input while indexing objects");
        pending += children;
        if (object) {
            srl_splitter_remember_object(aTHX_ splitter, scan, here);
        } else if (tag == SRL_HDR_REFP || tag == SRL_HDR_ALIAS) {
            UV target;
            operand.pos++;
            target = srl_read_varint_uv_offset(aTHX_ &operand, " while indexing objects");
            if (target <= root_end && SRL_SPLITTER_TARGET_IS_TRACKED(&scan, target))
                splitter->root_referenced = 1;
            if (weak_reference && tag == SRL_HDR_REFP)
                srl_splitter_store_offset(aTHX_ &splitter->weak_targets, target, 1);
            if ((splitter->weak_targets && PTABLE_fetch(splitter->weak_targets, INT2PTR(void *, target)))
                || (tag == SRL_HDR_ALIAS && splitter->object_for_referent
                    && PTABLE_fetch(splitter->object_for_referent, INT2PTR(void *, target))))
                srl_splitter_store_offset(aTHX_ &splitter->keep_through, target, here);
        }
        if (tag == SRL_HDR_WEAKEN) {
            weak_reference = 1;
        } else if (weak_reference && !object && tag != SRL_HDR_PAD) {
            weak_referent = tag == SRL_HDR_REFN;
            weak_reference = 0;
        }
    }
    if (splitter->weak_targets) {
        PTABLE_free(splitter->weak_targets);
        splitter->weak_targets = NULL;
    }
    splitter->indexed = 1;
}

SRL_STATIC_INLINE int
srl_splitter_parse(pTHX_ srl_splitter_t *splitter)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);

    while (!srl_stack_empty(&splitter->status_stack)) {
        UV status = srl_splitter_pop(aTHX_ splitter);
        if (status == ST_REPEAT_VALUES) {
            UV remaining = srl_splitter_pop(aTHX_ splitter) - 1;
            srl_splitter_repeat(aTHX_ splitter, remaining, ST_REPEAT_VALUES);
            status = ST_VALUE;
        }

        SRL_SPLITTER_TRACE("* ITERATING -- deepness value: %"UVuf, splitter->deepness);
        switch (status) {
        case ST_TRACKED_END:
            PTABLE_store(splitter->tracked_end, INT2PTR(void *, srl_splitter_pop(aTHX_ splitter)),
                         (void *)buf->pos);
            break;
        case ST_OBJECT_REFERENT:
            splitter->object_reference = 1;
            break;
        case ST_EMIT_REFN: {
            const U8 refn = SRL_HDR_REFN;
            srl_splitter_cat(aTHX_ splitter, &refn, 1);
            break;
        }
        case ST_DEEPNESS_UP:
            splitter->deepness--;
            break;
        case ST_LITERAL_MODIFIERS: {
            U8 tag;
            UV len;
            SRL_RDR_ASSERT_SPACE(buf, 1, " while reading regexp modifier tag");
            tag = *buf->pos++ & ~SRL_HDR_TRACK_FLAG;
            if (tag < SRL_HDR_SHORT_BINARY_LOW || tag > SRL_HDR_SHORT_BINARY_HIGH)
                SRL_RDR_ERROR(buf, "Expecting SHORT_BINARY for modifiers of regexp");
            len = SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag);
            SRL_RDR_ASSERT_SPACE(buf, len, " while reading regexp modifiers");
            buf->pos += len;
            break;
        }
        case ST_VALUE: {
            U8 tag;

            /* A tracked PAD can be the target of ALIAS or REFP to the
             * value after the padding. Remember every such wire offset. */
            do {
                SRL_RDR_ASSERT_SPACE(buf, 1, " while reading a tag");
                tag = *buf->pos;
                splitter->tag_is_tracked = tag & SRL_HDR_TRACK_FLAG;
                if (splitter->tag_is_tracked) {
                    const UV origin_offset = (UV)SRL_RDR_BODY_POS_OFS(buf);
                    if (!splitter->indexed) srl_splitter_index_objects(aTHX_ splitter);
                    if (splitter->keep_through) {
                        UV until = PTR2UV(PTABLE_fetch(splitter->keep_through, INT2PTR(void *, origin_offset)));
                        if (until > splitter->chunk_keep_through)
                            splitter->chunk_keep_through = until;
                    }
                    tag &= ~SRL_HDR_TRACK_FLAG;
                    if (!PTABLE_fetch(splitter->offset_tbl, INT2PTR(void *, origin_offset))) {
                        const UV new_offset = srl_splitter_chunk_offset(splitter, buf->pos);
                        PTABLE_store(splitter->offset_tbl, INT2PTR(void *, origin_offset), INT2PTR(void *, new_offset));
                    }
                }
                buf->pos++;
            } while (tag == SRL_HDR_PAD);
            if (splitter->tag_is_tracked) {
                UV origin = (UV)(buf->pos - 1 - buf->body_pos);
                if (!splitter->tracked_end)
                    splitter->tracked_end = PTABLE_new();
                if (!PTABLE_fetch(splitter->tracked_end, INT2PTR(void *, origin)))
                    splitter->track_end_offset = origin;
            }
            srl_splitter_read_tag(aTHX_ splitter, tag);
            splitter->object_reference = 0;
            if (splitter->track_end_offset) {
                PTABLE_store(splitter->tracked_end, INT2PTR(void *, splitter->track_end_offset),
                             (void *)buf->pos);
                splitter->track_end_offset = 0;
            }
            splitter->tag_is_tracked = 0;
            break;
        }
        case ST_ABSOLUTE_JUMP:
            /* before jumping back, copy what we have parsed */
            srl_splitter_flush(aTHX_ splitter, NULL, NULL);
            buf->pos = buf->start + srl_splitter_pop(aTHX_ splitter);
            splitter->chunk_iter_start = buf->pos;
            break;
        default:
            croak("unknown stack value %"UVuf, status);
        }

        if (splitter->deepness == 0) {
            /* we have parsed a full element of the top level array */
            splitter->chunk_nb_elts++;
            if (!splitter->root_referenced && (UV)SRL_RDR_BODY_POS_OFS(buf) > splitter->chunk_keep_through
                && splitter->chunk_size + (UV)(buf->pos - splitter->chunk_iter_start) >= splitter->size_limit) {
                srl_splitter_flush(aTHX_ splitter, NULL, NULL);
                return 1;
            }
        }
    }

    if (splitter->deepness != 0)
        croak("Something wrong happens: parsing finished but deepness is not zero");

    /* finished: we have a chunk if there is anything left to copy, or if
     * something was copied already */
    return srl_splitter_flush(aTHX_ splitter, NULL, NULL) || splitter->chunk_size > 0;
}

SRL_STATIC_INLINE void
srl_splitter_read_tag(pTHX_ srl_splitter_t *splitter, U8 tag)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    const U8 *tag_pos = buf->pos - 1;
    UV len;

    /* strings first, they may be deduplicated */
    if (tag >= SRL_HDR_SHORT_BINARY_LOW) {
        len = tag & SRL_MASK_SHORT_BINARY_LEN;
        SRL_RDR_ASSERT_SPACE(buf, len, " while reading SHORT_BINARY");
        srl_splitter_read_string(aTHX_ splitter, tag_pos, len, 0);
        return;
    }
    if (tag == SRL_HDR_BINARY || tag == SRL_HDR_STR_UTF8) {
        len = srl_read_varint_uv_length(aTHX_ buf, " while reading BINARY or STR_UTF8");
        srl_splitter_read_string(aTHX_ splitter, tag_pos, len, tag == SRL_HDR_STR_UTF8);
        return;
    }

    /* the other self-contained values are copied as they are */
    if (srl_reader_skip_scalar(aTHX_ buf, tag, splitter->input_protocol_version, 1))
        return;

    if (tag >= SRL_HDR_HASHREF_LOW && tag <= SRL_HDR_HASHREF_HIGH) {
        srl_splitter_deeper(aTHX_ splitter);
        srl_splitter_push_values(aTHX_ splitter, 2 * (UV)(tag & SRL_MASK_HASHREF_COUNT));
        return;
    }
    if (tag >= SRL_HDR_ARRAYREF_LOW && tag <= SRL_HDR_ARRAYREF_HIGH) {
        srl_splitter_deeper(aTHX_ splitter);
        srl_splitter_push_values(aTHX_ splitter, tag & SRL_MASK_ARRAYREF_COUNT);
        return;
    }

    switch (tag) {
        case SRL_HDR_HASH:
            len = srl_read_varint_uv_count(aTHX_ buf, " while reading HASH");
            srl_splitter_deeper(aTHX_ splitter);
            srl_splitter_push_values(aTHX_ splitter, 2 * len);
            break;
        case SRL_HDR_ARRAY:
            len = srl_read_varint_uv_count(aTHX_ buf, " while reading ARRAY");
            srl_splitter_deeper(aTHX_ splitter);
            srl_splitter_push_values(aTHX_ splitter, len);
            break;
        case SRL_HDR_REFN:
            /* Replaying a cross-chunk target may encounter a referent
             * already emitted in this chunk. Keep its identity (including
             * cycles through a chunk element slot) instead of duplicating
             * its inline definition. The saved end is from its first scan. */
            if (splitter->tracked_end && buf->pos < buf->end && (*buf->pos & SRL_HDR_TRACK_FLAG)) {
                void *key = INT2PTR(void *, (UV)SRL_RDR_BODY_POS_OFS(buf));
                void *dest = PTABLE_fetch(splitter->offset_tbl, key);
                const U8 *end = (const U8 *)PTABLE_fetch(splitter->tracked_end, key);
                if (dest && end) {
                    srl_splitter_flush(aTHX_ splitter, tag_pos, end);
                    srl_splitter_cat_varint(aTHX_ splitter,
                        splitter->tag_is_tracked ? SRL_HDR_REFP | SRL_HDR_TRACK_FLAG : SRL_HDR_REFP,
                        PTR2UV(dest));
                    buf->pos = end;
                    break;
                }
            }
            /* FALLTHROUGH */
        case SRL_HDR_WEAKEN:
            srl_splitter_deeper(aTHX_ splitter);
            srl_splitter_push(aTHX_ splitter, ST_VALUE);
            break;
        case SRL_HDR_OBJECT:
        case SRL_HDR_OBJECT_FREEZE:
            /* class name and object */
            srl_splitter_deeper(aTHX_ splitter);
            srl_splitter_push(aTHX_ splitter, ST_VALUE);
            srl_splitter_push(aTHX_ splitter, ST_OBJECT_REFERENT);
            srl_splitter_push(aTHX_ splitter, ST_VALUE);
            break;
        case SRL_HDR_REGEXP:
            srl_splitter_deeper(aTHX_ splitter);
            srl_splitter_push(aTHX_ splitter, ST_LITERAL_MODIFIERS);
            srl_splitter_push(aTHX_ splitter, ST_VALUE);
            break;
        case SRL_HDR_REFP:            srl_splitter_read_refp(aTHX_ splitter);        break;
        case SRL_HDR_OBJECTV:         srl_splitter_read_objectv(aTHX_ splitter, 0);  break;
        case SRL_HDR_OBJECTV_FREEZE:  srl_splitter_read_objectv(aTHX_ splitter, 1);  break;
        case SRL_HDR_ALIAS:           srl_splitter_read_alias(aTHX_ splitter);       break;
        case SRL_HDR_COPY:            srl_splitter_read_copy(aTHX_ splitter);        break;
        default:
            SRL_RDR_ERROR_UNIMPLEMENTED(buf, tag, SRL_TAG_NAME(tag));
    }
}

/* Return an earlier string definition in this chunk or register the new
 * literal at new_offset. COPY tags themselves are never string definitions. */
SRL_STATIC_INLINE UV
srl_splitter_seen_string(pTHX_ srl_splitter_t *splitter, const U8 *bytes,
                         UV len, int is_utf8, UV new_offset)
{
    HV *seen = is_utf8 ? splitter->dedupe_utf8 : splitter->dedupe_binary;
    SV **svp;
    if (len > I32_MAX)
        return 0;
    svp = hv_fetch(seen, (const char *)bytes, (I32)len, 0);
    if (svp)
        return SvUV(*svp);
    (void)hv_store(seen, (const char *)bytes, (I32)len, newSVuv(new_offset), 0);
    return 0;
}

SRL_STATIC_INLINE void
srl_splitter_read_string(pTHX_ srl_splitter_t *splitter, const U8 *tag_pos, UV len, int is_utf8)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    UV previous = srl_splitter_seen_string(aTHX_ splitter, buf->pos, len, is_utf8,
                                            srl_splitter_chunk_offset(splitter, tag_pos));
    if (previous) {
        srl_splitter_flush(aTHX_ splitter, tag_pos, buf->pos + len);
        srl_splitter_cat_varint(aTHX_ splitter,
                                splitter->tag_is_tracked ? SRL_HDR_COPY | SRL_HDR_TRACK_FLAG : SRL_HDR_COPY,
                                previous);
    }
    buf->pos += len;
}

SRL_STATIC_INLINE void
srl_splitter_read_refp(pTHX_ srl_splitter_t *splitter)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    const U8 *tag_pos = buf->pos - 1;
    const UV offset = srl_read_varint_uv_offset(aTHX_ buf, " while reading REFP");
    void *new_offset;

    /* copy what precedes the REFP, which is replaced */
    srl_splitter_flush(aTHX_ splitter, tag_pos, NULL);

    new_offset = PTABLE_fetch(splitter->offset_tbl, INT2PTR(void *, offset));
    if (new_offset) {
        /* the referent is in this chunk: point at it */
        srl_splitter_cat_varint(aTHX_ splitter,
                                splitter->tag_is_tracked ? SRL_HDR_REFP | SRL_HDR_TRACK_FLAG : SRL_HDR_REFP,
                                PTR2UV(new_offset));
    } else {
        /* otherwise copy the referent here, behind a REFN; only a tracked
         * item can be referenced, which also stops the copy from being
         * expanded again for every reference in this chunk */
        void *object = !splitter->object_reference && splitter->object_for_referent
                     ? PTABLE_fetch(splitter->object_for_referent, INT2PTR(void *, offset)) : NULL;
        U8 prefix = SRL_HDR_REFN;
        UV classname = 0;
        if (expect_false(!SRL_SPLITTER_TARGET_IS_TRACKED(buf, offset)))
            SRL_RDR_ERRORf1(buf, "REFP(%"UVuf") references an unknown item", offset);
        if (object) {
            srl_reader_buffer_t source = *buf;
            U8 objtag;
            source.pos = source.body_pos + PTR2UV(object);
            objtag = *source.pos++ & ~SRL_HDR_TRACK_FLAG;
            classname = objtag == SRL_HDR_OBJECTV || objtag == SRL_HDR_OBJECTV_FREEZE
                      ? srl_read_varint_uv_offset(aTHX_ &source, " while reading OBJECTV")
                      : (UV)SRL_RDR_BODY_POS_OFS(&source);
            prefix = objtag == SRL_HDR_OBJECT_FREEZE || objtag == SRL_HDR_OBJECTV_FREEZE
                   ? SRL_HDR_OBJECT_FREEZE : SRL_HDR_OBJECT;
        }
        if (splitter->tag_is_tracked) prefix |= SRL_HDR_TRACK_FLAG;
        srl_splitter_cat(aTHX_ splitter, &prefix, 1);
        srl_splitter_deeper(aTHX_ splitter);
        {
            void *owner = splitter->object_for_reference
                        ? PTABLE_fetch(splitter->object_for_reference, INT2PTR(void *, offset)) : NULL;
            srl_splitter_jump(aTHX_ splitter, owner ? PTR2UV(owner) : offset);
        }
        if (object) {
            /* Emit the class, REFN, then the referent. The class and the
             * referent use ordinary offset and string rewriting. */
            srl_splitter_push(aTHX_ splitter, ST_EMIT_REFN);
            srl_splitter_jump(aTHX_ splitter, classname);
        }
    }
}

SRL_STATIC_INLINE void
srl_splitter_read_objectv(pTHX_ srl_splitter_t *splitter, int is_freeze)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    const U8 *tag_pos = buf->pos - 1;
    const UV offset = srl_read_varint_uv_offset(aTHX_ buf, " while reading OBJECTV");
    U8 tag = is_freeze ? SRL_HDR_OBJECT_FREEZE : SRL_HDR_OBJECT;

    if (expect_false(!SRL_SPLITTER_IS_STRING_TAG(SRL_SPLITTER_TARGET_TAG(buf, offset))))
        SRL_RDR_ERRORf1(buf, "OBJECTV class name at offset %"UVuf" is not a string", offset);

    /* Replace the OBJECTV with an OBJECT and a copy of the class name;
     * string deduplication may turn the copy back into a COPY. */
    srl_splitter_flush(aTHX_ splitter, tag_pos, NULL);
    if (splitter->tag_is_tracked)
        tag |= SRL_HDR_TRACK_FLAG;
    srl_splitter_cat(aTHX_ splitter, &tag, 1);

    /* the object comes after the class name, and the stack pops in reverse */
    srl_splitter_deeper(aTHX_ splitter);
    srl_splitter_push(aTHX_ splitter, ST_VALUE);
    srl_splitter_push(aTHX_ splitter, ST_OBJECT_REFERENT);
    srl_splitter_jump(aTHX_ splitter, offset);
}

SRL_STATIC_INLINE void
srl_splitter_read_copy(pTHX_ srl_splitter_t *splitter)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    const U8 *tag_pos = buf->pos - 1;
    const UV offset = srl_read_varint_uv_offset(aTHX_ buf, " while reading COPY");
    srl_reader_buffer_t source = *buf;
    const U8 *start = buf->body_pos + offset;
    U8 tag = *start & ~SRL_HDR_TRACK_FLAG;
    U8 tracking = splitter->tag_is_tracked ? SRL_HDR_TRACK_FLAG : 0;
    UV previous = 0;

    /* The source must fit wholly before the COPY. Reading it here, without
     * a parser jump, leaves the source's alias targets untouched. */
    source.pos = start + 1;
    source.end = tag_pos;
    if (!srl_reader_skip_scalar(aTHX_ &source, tag, splitter->input_protocol_version, 1))
        SRL_RDR_ERRORf1(buf, "Unsupported compound or indirect COPY target at offset %"UVuf, offset);

    if (SRL_SPLITTER_IS_STRING_TAG(tag)) {
        const U8 *end = source.pos;
        UV len;
        source.pos = start + 1;
        len = tag >= SRL_HDR_SHORT_BINARY_LOW
            ? SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag)
            : srl_read_varint_uv_length(aTHX_ &source, " while reading copied string");
        previous = srl_splitter_seen_string(aTHX_ splitter, end - len, len, tag == SRL_HDR_STR_UTF8,
                                             srl_splitter_chunk_offset(splitter, tag_pos));
        source.pos = end;
    }
    srl_splitter_flush(aTHX_ splitter, tag_pos, NULL);
    if (previous) {
        srl_splitter_cat_varint(aTHX_ splitter, SRL_HDR_COPY | tracking, previous);
    } else {
        tag |= tracking;
        srl_splitter_cat(aTHX_ splitter, &tag, 1);
        srl_splitter_cat(aTHX_ splitter, start + 1, source.pos - (start + 1));
    }
}

SRL_STATIC_INLINE void
srl_splitter_read_alias(pTHX_ srl_splitter_t *splitter)
{
    srl_reader_buffer_t *buf = SRL_SPLITTER_BUF(splitter);
    const U8 *tag_pos = buf->pos - 1;
    const UV offset = srl_read_varint_uv_offset(aTHX_ buf, " while reading ALIAS");
    void *new_offset;

    srl_splitter_flush(aTHX_ splitter, tag_pos, NULL);

    new_offset = PTABLE_fetch(splitter->offset_tbl, INT2PTR(void *, offset));
    if (new_offset) {
        U8 alias = splitter->tag_is_tracked ? SRL_HDR_ALIAS | SRL_HDR_TRACK_FLAG : SRL_HDR_ALIAS;
        srl_splitter_cat_varint(aTHX_ splitter, alias, PTR2UV(new_offset));
    } else {
        /* otherwise duplicate the value here; only a tracked item can be
         * aliased */
        void *owner = splitter->object_for_reference
                    ? PTABLE_fetch(splitter->object_for_reference, INT2PTR(void *, offset)) : NULL;
        if (expect_false(!SRL_SPLITTER_TARGET_IS_TRACKED(buf, offset)))
            SRL_RDR_ERRORf1(buf, "ALIAS(%"UVuf") references an unknown item", offset);
        if (splitter->tag_is_tracked) {
            /* The replacement can start with an untracked class wrapper.
             * Keep the ALIAS offset registered independently of that tag. */
            const U8 pad = SRL_HDR_PAD | SRL_HDR_TRACK_FLAG;
            srl_splitter_cat(aTHX_ splitter, &pad, 1);
        }
        srl_splitter_deeper(aTHX_ splitter);
        srl_splitter_jump(aTHX_ splitter, owner ? PTR2UV(owner) : offset);
    }
}

/* chunks */

SV *
srl_splitter_next_chunk(pTHX_ srl_splitter_t *splitter)
{
    srl_buffer_t *chunk = &splitter->chunk;
    STRLEN header_len, count_ofs, count_len;
    U8 version = splitter->input_protocol_version;
    SV *result;

    /* Parsing and compression consume state before an error can be raised.
     * A failed call must not subsequently return a chunk with missing data. */
    if (splitter->failed)
        croak("Cannot continue after a failed next_chunk");
    splitter->failed = 1;
    if (splitter->root_tracked && !splitter->indexed)
        srl_splitter_index_objects(aTHX_ splitter);

    /* Chunk bodies are copied from the input, so a chunk has the protocol
     * version of the input; at least 3 for the magic string we write, and 4
     * for zstd compression. */
    if (version < 3)
        version = 3;
    if (version < 4 && splitter->compress_flags == SRL_F_COMPRESS_ZSTD)
        version = 4;

    /* tables are per chunk */
    PTABLE_clear(splitter->offset_tbl);
    hv_clear(splitter->dedupe_binary);
    hv_clear(splitter->dedupe_utf8);

    chunk->pos = chunk->start;
    splitter->chunk_size = 0;
    splitter->chunk_nb_elts = 0;
    splitter->chunk_keep_through = 0;
    splitter->chunk_iter_start = splitter->buf.pos;

    srl_buf_cat_str_s(chunk, SRL_MAGIC_STRING_HIGHBIT);
    srl_buf_cat_char(chunk, (char)version);
    if (splitter->header_len)
        srl_buf_cat_str(chunk, splitter->header_str, splitter->header_len);
    else
        srl_buf_cat_char(chunk, '\0');
    header_len = BUF_POS_OFS(chunk);
    SRL_UPDATE_BODY_POS(chunk, version);

    if (version >= 7) {
        const U8 *declarations = splitter->buf.body_pos + 1;
        STRLEN declarations_len = splitter->buf.body_start - declarations;
        srl_buf_cat_str(chunk, (const char *)declarations, declarations_len);
    }

    /* the element count is written as the largest possible count, and
     * shrunk to the real one once we know it */
    {
        U8 refn = SRL_HDR_REFN, array = SRL_HDR_ARRAY;
        if (splitter->root_referenced) {
            UV offset, dest = BODY_POS_OFS(chunk);
            UV last = splitter->root_array_tag ? splitter->root_array_tag : splitter->root_ref_tag;
            for (offset = splitter->buf.body_start - splitter->buf.body_pos; offset <= last; offset++) {
                if (!SRL_SPLITTER_TARGET_IS_TRACKED(&splitter->buf, offset)) continue;
                if (offset <= splitter->root_ref_tag) refn |= SRL_HDR_TRACK_FLAG;
                else array |= SRL_HDR_TRACK_FLAG;
                PTABLE_store(splitter->offset_tbl, INT2PTR(void *, offset),
                             INT2PTR(void *, dest + (offset > splitter->root_ref_tag)));
            }
        }
        srl_buf_cat_char(chunk, refn);
        srl_buf_cat_char(chunk, array);
    }
    count_ofs = BUF_POS_OFS(chunk);
    srl_buf_cat_varint(aTHX_ chunk, 0, splitter->input_nb_elts);
    count_len = BUF_POS_OFS(chunk) - count_ofs;

    if (!srl_splitter_parse(aTHX_ splitter)) {
        splitter->failed = 0;
        return newSV(0);
    }

    srl_update_varint_from_to(aTHX_ chunk->start + count_ofs,
                              chunk->start + count_ofs + count_len - 1,
                              splitter->chunk_nb_elts);

    if (splitter->header_count_idx != -1) {
        U8 *slot = chunk->start + SRL_MAGIC_STRLEN + splitter->header_count_idx;
        U8 *end = slot + SRL_HEADER_COUNT_PAYLOAD_LENGTH;
        U8 *tag = end - srl_varint_length(aTHX_ splitter->chunk_nb_elts);
        U8 tracking = *slot & SRL_HDR_TRACK_FLAG;
        /* Array counts fit in I32_MAX, at most five VARINT bytes. Leading
         * PAD keeps the original tracking offset and belongs to this value
         * even when the following field is a hash key. */
        memset(slot, SRL_HDR_PAD, tag - slot);
        *tag = SRL_HDR_VARINT;
        *slot |= tracking;
        srl_update_varint_from_to(aTHX_ tag + 1, end, splitter->chunk_nb_elts);
    }

    if (splitter->compress_flags)
        srl_compress_body(aTHX_ chunk, header_len, splitter->compress_flags,
                          splitter->compress_level, &splitter->snappy_workmem);

    result = newSVpvn((const char *)chunk->start, BUF_POS_OFS(chunk));
    splitter->failed = 0;
    return result;
}
