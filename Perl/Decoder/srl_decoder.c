/* Must be defined before including Perl header files or we slow down by 2x! */
#define PERL_NO_GET_CONTEXT

#ifdef __cplusplus
extern "C" {
#endif
#include "EXTERN.h"
#include "perl.h"
#include "XSUB.h"
#define NEED_newSV_type
#define NEED_newSVpvn_flags
#include "ppport.h"
#ifdef __cplusplus
}
#endif

#ifndef PERL_VERSION
#    include <patchlevel.h>
#    if !(defined(PERL_VERSION) || (PERL_SUBVERSION > 0 && defined(PATCHLEVEL)))
#        include <could_not_find_Perl_patchlevel.h>
#    endif
#    define PERL_REVISION       5
#    define PERL_VERSION        PATCHLEVEL
#    define PERL_SUBVERSION     PERL_SUBVERSION
#endif
#if PERL_VERSION < 8
#   define PERL_MAGIC_qr                  'r' /* precompiled qr// regex */
#   define BFD_Svs_SMG_OR_RMG SVs_RMG
#elif ((PERL_VERSION==8) && (PERL_SUBVERSION >= 1) || (PERL_VERSION>8))
#   define BFD_Svs_SMG_OR_RMG SVs_SMG
#   define MY_PLACEHOLDER PL_sv_placeholder
#else
#   define BFD_Svs_SMG_OR_RMG SVs_RMG
#   define MY_PLACEHOLDER PL_sv_undef
#endif
#if (((PERL_VERSION == 9) && (PERL_SUBVERSION >= 4)) || (PERL_VERSION > 9))
#   define NEW_REGEX_ENGINE 1
#endif
#if (((PERL_VERSION == 8) && (PERL_SUBVERSION >= 1)) || (PERL_VERSION > 8))
#define MY_CAN_FIND_PLACEHOLDERS
#define HAS_SV2OBJ
#endif
#if (PERL_VERSION < 10)
#   define FIXUP_RITER 1
#endif
#if (PERL_VERSION >= 10)
#   define FAST_IV 1
#endif

#if defined(__CYGWIN__)
/* Cygwin's main thread stack is set by the Perl executable. */
#define DEFAULT_MAX_RECUR_DEPTH 4096
#else
#define DEFAULT_MAX_RECUR_DEPTH 8192
#endif
#define PARANOID_MAX_RECUR_DEPTH 2048
#define PARANOID_MAX_UNCOMPRESSED_SIZE (256 * 1024 * 1024)
#define PARANOID_MAX_STRING_LENGTH (64 * 1024 * 1024)
#define PARANOID_MAX_ARRAY_ENTRIES 1000000
#define PARANOID_MAX_HASH_ENTRIES 250000

#if !defined(HAVE_CSNAPPY)
# include "snappy/csnappy_decompress.c"
#endif

#include "srl_decoder.h"

#include "srl_common.h"
#include "srl_float.h"
#include "srl_reader_skip.h"
#include "ptable.h"
#include "srl_reader.h"
#include "srl_reader_error.h"
#include "srl_reader_varint.h"
#include "srl_reader_misc.h"
#include "srl_reader_decompress.h"
#include "srl_protocol.h"
#include "srl_taginfo.h"
#include "srl_siphash.h"
#include "srl_checksum_policy.h"
#include "srl_reader_checksum.h"

/* 5.8.8 and earlier have a nasty bug in their handling of overloading:
 * The overload-flag is set on the referer of the blessed object instead of
 * the referent. That means that our late-bless logic breaks for
 * multiply-occurring objects.
 * So for 5.8.8 and earlier, the easiest workaround is to bless as we go
 * instead of blessing at the end of a decode run. Additionally, on repeatedly
 * encountered objects (REFP), we have to check the stash of the referent for
 * overloadedness and set the OVERLOAD flag (AMAGIC_on) on the NEW referer.
 *
 * Details on the perl bug in perl589delta.pod,
 * see "Reblessing overloaded objects now works".
 *
 * This is potentially a security problem (destructors!), but we really need
 * this to work on 5.8.5 for now, so let's make it work.
 * Another way of making it work might be to keep track of all occurrences
 * of objects and fix them up afterwards. That seems even more intrusive.
 * Please prove us wrong, though, since it's semantically a better fix.
 *
 * --Eric and Steffen
 */
#if ((PERL_VERSION == 8) && (PERL_SUBVERSION >= 9) || (PERL_VERSION > 8))
#  define USE_588_WORKAROUND 0
#else
#  define USE_588_WORKAROUND 1
#endif

/* V1 offsets are relative to the packet, so nonzero offsets can still
 * address header bytes. V2+ offsets start at one within each body. */
SRL_STATIC_INLINE UV
srl_read_backref_offset(pTHX_ srl_decoder_t *dec, const char *errstr)
{
    const UV ofs = srl_read_varint_uv_offset(aTHX_ dec->pbuf, errstr);
    if (expect_false(ofs < dec->min_backref_offset))
        SRL_RDR_ERRORf1(dec->pbuf, "Back-reference offset points before the document body%s", errstr);
    return ofs;
}

/* predeclare all our subs so we have one definitive authority for their signatures */
SRL_STATIC_INLINE SV *srl_fetch_item(pTHX_ srl_decoder_t *dec, UV item, const char * const tag_name);

/* these three are "Public" */
srl_decoder_t *srl_build_decoder_struct(pTHX_ HV *opt, sv_with_hash *options,
                                        const U8 *known_option_heads,
                                        const U8 *known_option_next); /* constructor */
void srl_destroy_decoder(pTHX_ srl_decoder_t *dec);                 /* destructor  - called from ->DESTROY() */
void srl_decoder_destructor_hook(pTHX_ void *p);                    /* destructor hook - called automagically */

/* the top level components of the decode process - called by srl_decode_into() */
/* srl_begin_decoding: set up the decoder to handle a given var */
SRL_STATIC_INLINE srl_decoder_t *srl_begin_decoding(pTHX_ srl_decoder_t *dec, SV *src, UV start_offset, int copy_input);
SRL_STATIC_INLINE void srl_read_header(pTHX_ srl_decoder_t *dec, SV *header_user_data); /* read/validate header */
SRL_STATIC_INLINE void srl_read_single_value(pTHX_ srl_decoder_t *dec, SV* into, SV** container); /* main recursive dump routine */
SRL_STATIC_INLINE void srl_read_single_value_ex(pTHX_ srl_decoder_t *dec, SV* into, SV** container, int is_refn_referent);
SRL_STATIC_INLINE void srl_finalize_structure(pTHX_ srl_decoder_t *dec);             /* optional finalize structure logic */
SRL_STATIC_INLINE void srl_clear_decoder(pTHX_ srl_decoder_t *dec);                 /* clean up decoder after a dump */
SRL_STATIC_INLINE void srl_clear_thaw_state(pTHX_ srl_decoder_t *dec);              /* discard pending frozen-object state */
SRL_STATIC_INLINE void srl_assert_input_unchanged(pTHX_ srl_decoder_t *dec);        /* croak if a callback modified the input */

/* the internal routines to handle each kind of object we have to deserialize */
static SRL_NOINLINE void srl_read_copy(pTHX_ srl_decoder_t *dec, SV* into);

static SRL_NOINLINE void srl_read_hash(pTHX_ srl_decoder_t *dec, SV* into, U8 tag);
static SRL_NOINLINE void srl_read_array(pTHX_ srl_decoder_t *dec, SV* into, U8 tag);
static SRL_NOINLINE void srl_read_regexp(pTHX_ srl_decoder_t *dec, SV* into);

SRL_STATIC_INLINE void srl_read_refp(pTHX_ srl_decoder_t *dec, SV* into);
SRL_STATIC_INLINE void srl_read_refn(pTHX_ srl_decoder_t *dec, SV* into);
SRL_STATIC_INLINE void srl_read_weaken(pTHX_ srl_decoder_t *dec, SV* into);
static SRL_NOINLINE void srl_read_long_double(pTHX_ srl_decoder_t *dec, SV* into);
SRL_STATIC_INLINE void srl_read_double(pTHX_ srl_decoder_t *dec, SV* into);
SRL_STATIC_INLINE void srl_read_float(pTHX_ srl_decoder_t *dec, SV* into);
static SRL_NOINLINE void srl_read_float_128(pTHX_ srl_decoder_t *dec, SV* into);
SRL_STATIC_INLINE void srl_read_string(pTHX_ srl_decoder_t *dec, int is_utf8, SV* into);
SRL_STATIC_INLINE void srl_read_varint_into(pTHX_ srl_decoder_t *dec, SV* into, SV** container, const U8 *track_it);
SRL_STATIC_INLINE void srl_read_zigzag_into(pTHX_ srl_decoder_t *dec, SV* into, SV** container, const U8 *track_it);
static SRL_NOINLINE SRL_UNUSED void srl_read_reserved(pTHX_ srl_decoder_t *dec, U8 tag, SV* into);
SRL_STATIC_INLINE void srl_read_object(pTHX_ srl_decoder_t *dec, SV* into, U8 obj_tag, int read_class_name_only);
SRL_STATIC_INLINE void srl_read_objectv(pTHX_ srl_decoder_t *dec, SV* into, U8 obj_tag);

SRL_STATIC_INLINE void srl_track_sv(pTHX_ srl_decoder_t *dec, const U8 *track_pos, SV *sv);
SRL_STATIC_INLINE void srl_read_frozen_object(pTHX_ srl_decoder_t *dec, HV *class_stash, SV *into);
SRL_STATIC_INLINE SV * srl_follow_refp_alias_reference(pTHX_ srl_decoder_t *dec, UV offset, int is_refn_referent);
SRL_STATIC_INLINE AV * srl_follow_objectv_reference(pTHX_ srl_decoder_t *dec, UV offset);
SRL_STATIC_INLINE SV *srl_thaw_object(pTHX_ srl_decoder_t *dec, HV *class_stash, SV *sv);
SRL_STATIC_INLINE int srl_class_allowed(pTHX_ HV *allow_hash, SV *allow_cb, HV *class_stash);
SRL_STATIC_INLINE void srl_track_class(pTHX_ srl_decoder_t *dec, SV *class_entry);

/* FIXME unimplemented!!! */
static SRL_NOINLINE int srl_read_extend(pTHX_ srl_decoder_t *dec, SV* into);

#define DEPTH_INCREMENT(dec) STMT_START {                                           \
    if (expect_false(++dec->recursion_depth > dec->max_recursion_depth)) {                        \
            SRL_RDR_ERRORf1(dec->pbuf, "Reached recursion limit (%"UVuf") during deserialization",     \
            (UV)dec->max_recursion_depth);                               \
    }                                                                               \
} STMT_END

#define DEPTH_DECREMENT(dec) dec->recursion_depth--

#define SRL_CHECK_MAX_STRING_LENGTH(dec, len, kind) STMT_START {                  \
    if (expect_false((dec)->max_string_length != 0                            \
                     && (UV)(len) > (dec)->max_string_length)) {             \
        SRL_RDR_ERRORf3((dec)->pbuf,                                          \
            "Got input %s with length %"UVuf", configured maximum is %"UVuf, \
            (kind), (UV)(len), (UV)(dec)->max_string_length);                 \
    }                                                                          \
} STMT_END

#define IS_SRL_HDR_ARRAYREF(tag) (((tag) & SRL_HDR_ARRAYREF) == SRL_HDR_ARRAYREF)
#define IS_SRL_HDR_HASHREF(tag) (((tag) & SRL_HDR_HASHREF) == SRL_HDR_HASHREF)
#define IS_SRL_HDR_SHORT_BINARY(tag) (((tag) & SRL_HDR_SHORT_BINARY_LOW) == SRL_HDR_SHORT_BINARY_LOW)
#define SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag) ((tag) & SRL_MASK_SHORT_BINARY_LEN)


#define SRL_ASSERT_REF_PTR_TABLES(dec) STMT_START {     \
            if (expect_false( !(dec)->ref_stashes )) {  \
                (dec)->ref_stashes = PTABLE_new();      \
                (dec)->ref_bless_av = PTABLE_new();     \
            }                                           \
        } STMT_END

#define SRL_sv_set_rv_to(into,referent)             \
    STMT_START {                                    \
        SRL_prepare_SV_for_RV(into);                \
        SvTEMP_off(referent);                       \
        SvRV_set(into, referent);                   \
        SvROK_on(into);                             \
    } STMT_END

/* COPY offsets and lengths are bounded by the addressable input buffer.
 * UV matches that buffer's size on each Perl build; U32 would truncate
 * valid offsets in raw packets larger than 4 GiB on 64-bit Perl. */
#define COPY_OFFSET_ERROR_FMT_PREFIX "Corrupted COPY tag, offset %"UVuf" with length %"UVuf" must precede the tag's own offset"

STATIC void
srl_ptable_debug_callback(PTABLE_ENTRY_t *e)
{
    dTHX;
    printf("KEY=%"UVuf"\nVALUE:\n", (UV)e->key);
    sv_dump((SV *)e->value);
    printf("\n");
}

SRL_STATIC_INLINE void
srl_ptable_debug_dump(pTHX_ PTABLE_t *tbl)
{
    PTABLE_debug_dump(tbl, srl_ptable_debug_callback);
}

static U32
srl_decoder_option_id(pTHX_ sv_with_hash *options, U32 option_count,
                      const U8 *known_option_heads, const U8 *known_option_next,
                      U32 key_hash, const char *key_bytes, STRLEN key_len)
{
    U8 indexed = known_option_heads[key_hash & (SRL_OPTION_INDEX_BUCKETS - 1)];
    while (indexed) {
        U32 option_id = (U32)indexed - 1;
        STRLEN known_len;
        const char *known_bytes;
        if (options[option_id].hash == key_hash) {
            known_bytes = SvPV(options[option_id].sv, known_len);
            if (key_len == known_len && memEQ(key_bytes, known_bytes, key_len))
                return option_id;
        }
        indexed = known_option_next[option_id];
    }
    return option_count;
}

/* Multiple places in this file that want to use srl_read_varint_uv_length
 * but don't have a buffer struct handy. */
SRL_STATIC_INLINE UV
S_read_varint_uv_length_char_ptr(pTHX_ const unsigned char **from, const unsigned char *end, const char * const errstr)
{
    UV rv;
    srl_reader_buffer_t buf;
    buf.pos = *from;
    buf.end = end;
    buf.start = buf.pos; /* Keep error-offset pointer arithmetic defined. */
    rv = srl_read_varint_uv_length(aTHX_ &buf, errstr);
    *from = buf.pos;
    return rv;
}


/* PUBLIC ROUTINES */

/* Reads a limit option. SvUV() alone turns -1 into UV_MAX (no limit) and
 * truncates fractions, so require a non-negative integer. A false value
 * leaves the option at its default, as it did before validation was added. */
SRL_STATIC_INLINE UV
srl_limit_option_uv(pTHX_ SV *val, const char *name)
{
    NV nv;
    /* The validation may inspect the value more than once. Take one magic
     * snapshot so a tied option cannot return different values mid-check. */
    if (SvGMAGICAL(val))
        val = sv_2mortal(newSVsv(val));
    if (!SvTRUE(val))
        return 0;
    if (SvIOK(val))
        if (SvIsUV(val) || SvIVX(val) >= 0)
            return SvUV_nomg(val);
    if (looks_like_number(val)) {
        nv= SvNV_nomg(val);
        if (nv >= 0 && nv < UV_MAX_P1 && nv == Perl_floor(nv))
            return (UV)nv;
    }
    croak("The '%s' option must be a non-negative integer", name);
    return 0; /* not reached */
}

/* Builds the C-level configuration and state struct.
 * Construction errors release partially allocated state. */
srl_decoder_t *
srl_build_decoder_struct(pTHX_ HV *opt, sv_with_hash *options,
                         const U8 *known_option_heads, const U8 *known_option_next)
{
    srl_decoder_t *dec;
    SV *val;
    U8 checksum_policy = SRL_CHECKSUM_POLICY_VERIFY_IF_AVAILABLE;
    U8 undef_deadly_policy = SRL_UNDEF_DEADLY_UNDEF;
    SV *thaw_allow_classes_value = NULL;
    SV *allowed_classes_value = NULL;
    SV *allow_classes_value = NULL;
    SV *track_classes_value = NULL;
    SV *checksum_key = NULL;
    SV *checksum_policy_value = NULL;
    SV *unknown_option_policy_value = NULL;
    AV *unknown_option_keys = NULL;
    SV *alias_smallint_value = NULL;
    SV *alias_varint_under_value = NULL;

    ENTER;
    Newxz(dec, 1, srl_decoder_t);
    SAVEDESTRUCTOR_X(&srl_decoder_destructor_hook, (void *)dec);

    dec->ref_seenhash = NULL;
    dec->max_recursion_depth = DEFAULT_MAX_RECUR_DEPTH;
    dec->default_recursion_depth = DEFAULT_MAX_RECUR_DEPTH;
    dec->recursion_stack[0] = dec->recursion_stack[1] = NULL;
     /* 0 == any number for array, hash & string */
    dec->max_num_hash_entries = 0;
    dec->max_num_array_entries = 0;
    dec->max_string_length = 0;
    dec->max_uncompressed_size = 0;

    SRL_RDR_CLEAR(&dec->buf);
    dec->pbuf = &dec->buf;
    dec->zstd_dctx = NULL;

    /* Dispatch supplied options by their precomputed IDs. Dependent options
     * are collected here and resolved after the loop. */
    {
        U32 option_id;
        HE *entry;
        int no_thaw_set = 0;
        int no_thaw = 0;
        int no_bless = 0;
        int paranoid = 0;
        int refuse_objects_set = 0;
        int max_uncompressed_size_set = 0;
        int max_string_length_set = 0;
        int max_array_entries_set = 0;
        int max_hash_entries_set = 0;
        int max_recursion_depth_set = 0;
        int validate_utf8_set = 0;
        if (opt != NULL) {
            hv_iterinit(opt);
            while ((entry = hv_iternext(opt))) {
                SV *key = hv_iterkeysv(entry);
                STRLEN key_len;
                const char *key_bytes = SvPV(key, key_len);
                option_id = srl_decoder_option_id(aTHX_ options, SRL_DEC_OPT_COUNT,
                                                  known_option_heads, known_option_next,
                                                  HeHASH(entry), key_bytes, key_len);
                if (option_id == SRL_DEC_OPT_COUNT) {
                    if (!unknown_option_keys)
                        unknown_option_keys = (AV *)sv_2mortal((SV *)newAV());
                    av_push(unknown_option_keys, newSVsv(key));
                    continue;
                }
                val = HeVAL(entry);
                switch (option_id) {
                case SRL_DEC_OPT_IDX_ALIAS_SMALLINT:
                    alias_smallint_value = val;
                    break;
                case SRL_DEC_OPT_IDX_ALIAS_VARINT_UNDER:
                    alias_varint_under_value = val;
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_KEY_V1:
                    srl_set_checksum_key(aTHX_ &checksum_key, val);
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_KEY_V2:
                    srl_set_checksum_key(aTHX_ &checksum_key, val);
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_POLICY:
                    checksum_policy_value = val;
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_KEY:
                    srl_set_checksum_key(aTHX_ &checksum_key, val);
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_MODE:
                    /* Accepted for shared Encoder/Decoder configuration. The
                     * document, not this option, selects the reader algorithm. */
                    (void)srl_checksum_mode_from_sv(aTHX_ val, "checksum_mode");
                    break;
                case SRL_DEC_OPT_IDX_CHECKSUM_KEY_V3:
                    srl_set_checksum_key(aTHX_ &checksum_key, val);
                    break;
                case SRL_DEC_OPT_IDX_UNDEF_DEADLY_POLICY:
                    if (SvOK(val)) {
                        STRLEN len;
                        const char *policy = SvPVbyte(val, len);
                        if (memEQs(policy, len, "undef"))
                            undef_deadly_policy = SRL_UNDEF_DEADLY_UNDEF;
                        else if (memEQs(policy, len, "warn"))
                            undef_deadly_policy = SRL_UNDEF_DEADLY_WARN;
                        else if (memEQs(policy, len, "die"))
                            undef_deadly_policy = SRL_UNDEF_DEADLY_DIE;
                        else
                            croak("Invalid undef_deadly_policy; expected 'undef', 'warn', or 'die'");
                    }
                    break;
                case SRL_DEC_OPT_IDX_UNKNOWN_OPTION_POLICY:
                    unknown_option_policy_value = val;
                    break;
                case SRL_DEC_OPT_IDX_ALLOW_UNKNOWN_LONG_DOUBLE:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_ALLOW_UNKNOWN_LONG_DOUBLE);
                    break;
                case SRL_DEC_OPT_IDX_LEGACY_FLOAT_BYTEORDER:
                    {
                        STRLEN len;
                        const char *order = SvPV(val, len);
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_FLOAT_BYTEORDER_SET);
                        if (memEQs(order, len, "native"))
                            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_USE_NATIVE_FLOATS);
                        else if (memEQs(order, len, "big"))
                            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_BIG_ENDIAN_FLOATS);
                        else if (!memEQs(order, len, "little"))
                            croak("Invalid legacy_float_byteorder; expected native, little, or big");
                    }
                    break;
                case SRL_DEC_OPT_IDX_DESTRUCTIVE_INCREMENTAL:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_DESTRUCTIVE_INCREMENTAL);
                    break;
                case SRL_DEC_OPT_IDX_MAX_NUM_HASH_ENTRIES:
                    if (SvGMAGICAL(val))
                        val = sv_2mortal(newSVsv(val));
                    if (SvOK(val)) {
                        max_hash_entries_set = 1;
                        dec->max_num_hash_entries = srl_limit_option_uv(aTHX_ val, "max_num_hash_entries");
                    }
                    break;
                case SRL_DEC_OPT_IDX_MAX_RECURSION_DEPTH: {
                    if (SvGMAGICAL(val))
                        val = sv_2mortal(newSVsv(val));
                    if (SvOK(val)) {
                        UV limit = srl_limit_option_uv(aTHX_ val, "max_recursion_depth");
                        max_recursion_depth_set = 1;
                        if (limit) {
                            dec->max_recursion_depth = limit;
                            dec->default_recursion_depth = 0;
                        }
                    }
                    break;
                }
                case SRL_DEC_OPT_IDX_REFUSE_OBJECTS:
                    refuse_objects_set = 1;
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS);
                    break;
                case SRL_DEC_OPT_IDX_REFUSE_SNAPPY:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REFUSE_SNAPPY);
                    break;
                case SRL_DEC_OPT_IDX_REFUSE_ZLIB:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REFUSE_ZLIB);
                    break;
                case SRL_DEC_OPT_IDX_SET_READONLY:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_SET_READONLY);
                    break;
                case SRL_DEC_OPT_IDX_SET_READONLY_SCALARS:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_SET_READONLY_SCALARS);
                    break;
                case SRL_DEC_OPT_IDX_USE_UNDEF:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_USE_UNDEF);
                    break;
                case SRL_DEC_OPT_IDX_VALIDATE_UTF8:
                    validate_utf8_set = 1;
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_VALIDATE_UTF8);
                    break;
                case SRL_DEC_OPT_IDX_REFUSE_ZSTD:
                    if (SvTRUE(val))
                        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REFUSE_ZSTD);
                    break;
                case SRL_DEC_OPT_IDX_MAX_NUM_ARRAY_ENTRIES:
                    if (SvGMAGICAL(val))
                        val = sv_2mortal(newSVsv(val));
                    if (SvOK(val)) {
                        max_array_entries_set = 1;
                        dec->max_num_array_entries = srl_limit_option_uv(aTHX_ val, "max_num_array_entries");
                    }
                    break;
                case SRL_DEC_OPT_IDX_MAX_STRING_LENGTH:
                    if (SvGMAGICAL(val))
                        val = sv_2mortal(newSVsv(val));
                    if (SvOK(val)) {
                        max_string_length_set = 1;
                        dec->max_string_length = srl_limit_option_uv(aTHX_ val, "max_string_length");
                    }
                    break;
                case SRL_DEC_OPT_IDX_MAX_UNCOMPRESSED_SIZE:
                    if (SvGMAGICAL(val))
                        val = sv_2mortal(newSVsv(val));
                    if (SvOK(val)) {
                        max_uncompressed_size_set = 1;
                        dec->max_uncompressed_size = srl_limit_option_uv(aTHX_ val, "max_uncompressed_size");
                    }
                    break;
                case SRL_DEC_OPT_IDX_NO_THAW_OBJECTS:
                    no_thaw_set = 1;
                    no_thaw = SvTRUE(val) ? 1 : 0;
                    break;
                case SRL_DEC_OPT_IDX_THAW_ALLOW_CLASSES:
                    thaw_allow_classes_value = val;
                    break;
                case SRL_DEC_OPT_IDX_ALLOWED_CLASSES:
                    allowed_classes_value = val;
                    break;
                case SRL_DEC_OPT_IDX_ALLOW_CLASSES:
                    allow_classes_value = val;
                    break;
                case SRL_DEC_OPT_IDX_TRACK_CLASSES:
                    track_classes_value = val;
                    break;
                case SRL_DEC_OPT_IDX_PARANOID:
                    paranoid = SvTRUE(val) ? 1 : 0;
                    break;
                case SRL_DEC_OPT_IDX_THAW_DENY_ACTION:
                    if (SvOK(val)) {
                        STRLEN alen;
                        char *astr = SvPV(val, alen);
                        if (memEQs(astr, alen, "raw"))
                            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_THAW_DENY_RAW);
                        else if (!memEQs(astr, alen, "croak"))
                            croak("The 'thaw_deny_action' option must be 'croak' or 'raw'");
                    }
                    break;
                case SRL_DEC_OPT_IDX_NO_BLESS_OBJECTS:
                    no_bless = SvTRUE(val) ? 1 : 0;
                    break;
                default:
                    croak("Internal error: unhandled Decoder option ID %u", (unsigned int)option_id);
                }
            }
        }

        /* Traverse nested allow-lists after the options loop: the allow-list
         * may be the options hash itself, whose iterator must not be reset. */
        val = thaw_allow_classes_value;
        if (val && SvOK(val)) {
            SV *rv = SvROK(val) ? SvRV(val) : NULL;
            if (rv && SvTYPE(rv) == SVt_PVAV) {
                AV *av = (AV*)rv;
                SSize_t i, len = av_len(av) + 1;
                dec->thaw_allow_hash = newHV();
                for (i = 0; i < len; i++) {
                    SV **elem = av_fetch(av, i, 0);
                    if (elem && SvOK(*elem)) {
                        STRLEN klen;
                        char *kstr = SvPV(*elem, klen);
                        (void)hv_store(dec->thaw_allow_hash, kstr, SvUTF8(*elem) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
                    }
                }
            }
            else if (rv && SvTYPE(rv) == SVt_PVHV) {
                HV *src = (HV*)rv;
                HE *ent;
                dec->thaw_allow_hash = newHV();
                hv_iterinit(src);
                while ((ent = hv_iternext(src))) {
                    if (SvTRUE(HeVAL(ent))) {
                        STRLEN klen;
                        char *kstr = HePV(ent, klen);
                        (void)hv_store(dec->thaw_allow_hash, kstr, HeUTF8(ent) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
                    }
                }
            }
            else if (rv && SvTYPE(rv) == SVt_PVCV) {
                dec->thaw_allow_cb = newRV_inc(rv);
            }
            else {
                croak("The 'thaw_allow_classes' option must be an array ref, hash ref or code ref");
            }
        }

        val = track_classes_value;
        if (val && SvOK(val)) {
            SV *rv = SvROK(val) ? SvRV(val) : NULL;
            if (!rv || SvTYPE(rv) != SVt_PVHV)
                croak("The 'track_classes' option must be a hash ref");
            dec->track_classes = (HV *)SvREFCNT_inc(rv);
        }

        if (allow_classes_value && allowed_classes_value)
            croak("Specify only one of 'allow_classes' and 'allowed_classes'");
        val = allow_classes_value ? allow_classes_value : allowed_classes_value;
        if (val && SvOK(val)) {
            SV *rv = SvROK(val) ? SvRV(val) : NULL;
            if (rv && SvTYPE(rv) == SVt_PVAV) {
                AV *av = (AV*)rv;
                SSize_t i, len = av_len(av) + 1;
                dec->allow_hash = newHV();
                for (i = 0; i < len; i++) {
                    SV **elem = av_fetch(av, i, 0);
                    if (elem && SvOK(*elem)) {
                        STRLEN klen;
                        char *kstr = SvPV(*elem, klen);
                        (void)hv_store(dec->allow_hash, kstr, SvUTF8(*elem) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
                    }
                }
            }
            else if (rv && SvTYPE(rv) == SVt_PVHV) {
                HV *src = (HV*)rv;
                HE *ent;
                dec->allow_hash = newHV();
                hv_iterinit(src);
                while ((ent = hv_iternext(src))) {
                    if (SvTRUE(HeVAL(ent))) {
                        STRLEN klen;
                        char *kstr = HePV(ent, klen);
                        (void)hv_store(dec->allow_hash, kstr, HeUTF8(ent) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
                    }
                }
            }
            else if (rv && SvTYPE(rv) == SVt_PVCV) {
                dec->allow_cb = newRV_inc(rv);
            }
            else {
                croak("The 'allow_classes' option must be an array ref, hash ref or code ref");
            }
        }

        if (paranoid) {
            if (!max_recursion_depth_set)
                dec->max_recursion_depth = dec->default_recursion_depth = PARANOID_MAX_RECUR_DEPTH;
            if (!max_uncompressed_size_set)
                dec->max_uncompressed_size = PARANOID_MAX_UNCOMPRESSED_SIZE;
            if (!max_string_length_set)
                dec->max_string_length = PARANOID_MAX_STRING_LENGTH;
            if (!max_array_entries_set)
                dec->max_num_array_entries = PARANOID_MAX_ARRAY_ENTRIES;
            if (!max_hash_entries_set)
                dec->max_num_hash_entries = PARANOID_MAX_HASH_ENTRIES;
            if (!validate_utf8_set)
                SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_VALIDATE_UTF8);
            if (!unknown_option_policy_value)
                unknown_option_policy_value = sv_2mortal(newSVpvs("die"));
            if (!refuse_objects_set && !dec->allow_hash && !dec->allow_cb)
                SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS);
            if (!no_thaw_set && !dec->thaw_allow_hash && !dec->thaw_allow_cb)
                no_thaw = 1;
        }

        srl_handle_unknown_option_keys(aTHX_ unknown_option_keys, unknown_option_policy_value,
                                        "Sereal::Decoder", "Sereal::Decoder::UnknownOptionPolicy");

        if (no_thaw)
            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NO_THAW_OBJECTS);
        if (no_bless) {
            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NO_BLESS_OBJECTS);
            if (!no_thaw_set)
                SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NO_THAW_OBJECTS);
        }

        /* Paranoid requires authentication unless the caller explicitly
         * selects a different policy. Package defaults cannot silently
         * weaken this preset. */
        if (paranoid && (!checksum_policy_value || !SvOK(checksum_policy_value)))
            checksum_policy_value = sv_2mortal(newSVpvs("require_key"));
        checksum_policy = srl_get_checksum_policy(
            aTHX_ checksum_policy_value, "Sereal::Decoder::ChecksumPolicy");
        if (!checksum_key)
            checksum_key = srl_get_default_checksum_key(aTHX_ "Sereal::Decoder::DefaultKey");
        srl_validate_checksum_key(aTHX_ checksum_key, "checksum_key", checksum_policy);
        srl_validate_checksum_required_key(aTHX_ checksum_key, checksum_policy);
        dec->checksum.policy = checksum_policy;
        dec->undef_deadly_policy = undef_deadly_policy;
        srl_checksum_store_key(aTHX_ dec->checksum.key, &dec->checksum.has_key,
                               checksum_key, "checksum_key");

        /* alias_varint_under implies smallint aliasing; explicit alias_smallint
         * is used only when the varint threshold did not enable it already. */
        val = alias_varint_under_value;
        if (val && SvTRUE(val)) {
            UV max_alias_varint_under = (UV)IV_MAX;
            UV alias_varint_under = SvUV(val);
            UV max_u32 = (UV)(U32)~(U32)0;
            if (max_alias_varint_under > max_u32)
                max_alias_varint_under = max_u32;
            max_alias_varint_under -= 16;
            if (expect_false(alias_varint_under > max_alias_varint_under))
                croak("The 'alias_varint_under' option is too large for the decoder's alias cache");
            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_ALIAS_SMALLINT);
            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_ALIAS_VARINT);
            dec->alias_varint_under = alias_varint_under < 16 ? 16 : (IV)alias_varint_under;
            dec->alias_cache = newAV();
        }
        else {
            val = alias_smallint_value;
            if (val && SvTRUE(val)) {
                SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_ALIAS_SMALLINT);
                dec->alias_cache = newAV();
                dec->alias_varint_under = 16;
            }
        }

        if (dec->alias_varint_under) {
            av_extend(dec->alias_cache, 16 + dec->alias_varint_under);
            AvFILLp(dec->alias_cache)= 16 + dec->alias_varint_under - 1;
        }
    }
    dec->flags_readonly= SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_SET_READONLY ) ? 1 :
                         SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_SET_READONLY_SCALARS) ? 2 :
                         0;
    /* Keep the completed decoder when leaving the constructor's cleanup
     * scope. Its empty buffer makes the reuse hook a no-op. The caller
     * decides whether subsequent decodes should reuse this structure. */
    SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_REUSE);
    LEAVE;
    SRL_DEC_UNSET_OPTION(dec, SRL_F_DECODER_REUSE);
    return dec;
}

/* Clone a decoder whilst resetting ephemeral state on the clone. */
SRL_STATIC_INLINE srl_decoder_t *
srl_build_decoder_struct_alike(pTHX_ srl_decoder_t *proto)
{
    srl_decoder_t *dec;

    Newxz(dec, 1, srl_decoder_t);

    dec->ref_seenhash = NULL;
    dec->max_recursion_depth = proto->max_recursion_depth;
    dec->default_recursion_depth = proto->default_recursion_depth;
    dec->recursion_stack[0] = proto->recursion_stack[0];
    dec->recursion_stack[1] = proto->recursion_stack[1];
    dec->max_num_hash_entries = proto->max_num_hash_entries;
    dec->max_num_array_entries = proto->max_num_array_entries;
    dec->max_string_length = proto->max_string_length;
    dec->max_uncompressed_size = proto->max_uncompressed_size;
    dec->checksum = proto->checksum;
    dec->undef_deadly_policy = proto->undef_deadly_policy;

    if (proto->alias_cache) {
        dec->alias_cache = proto->alias_cache;
        SvREFCNT_inc(dec->alias_cache);
    }

    /* thaw allow-list is immutable config; share it with the clone. */
    if (proto->thaw_allow_hash) {
        dec->thaw_allow_hash = proto->thaw_allow_hash;
        SvREFCNT_inc((SV*)dec->thaw_allow_hash);
    }
    if (proto->thaw_allow_cb) {
        dec->thaw_allow_cb = proto->thaw_allow_cb;
        SvREFCNT_inc(dec->thaw_allow_cb);
    }
    if (proto->allow_hash) {
        dec->allow_hash = proto->allow_hash;
        SvREFCNT_inc((SV*)dec->allow_hash);
    }
    if (proto->allow_cb) {
        dec->allow_cb = proto->allow_cb;
        SvREFCNT_inc(dec->allow_cb);
    }
    if (proto->track_classes) {
        dec->track_classes = proto->track_classes;
        SvREFCNT_inc((SV*)dec->track_classes);
    }

    SRL_RDR_CLEAR(&dec->buf);
    dec->pbuf = &dec->buf;
    dec->zstd_dctx = NULL;
    dec->flags = proto->flags;
    dec->flags_readonly = proto->flags_readonly;
    dec->alias_varint_under = proto->alias_varint_under;
    SRL_DEC_RESET_VOLATILE_FLAGS(dec);

    return dec;
}

/* Explicit destructor */
void
srl_destroy_decoder(pTHX_ srl_decoder_t *dec)
{
    if (dec->zstd_dctx != NULL) {
        ZSTD_freeDCtx((ZSTD_DCtx *)dec->zstd_dctx);
        dec->zstd_dctx = NULL;
    }
    if (dec->ref_seenhash) {
        PTABLE_free(dec->ref_seenhash);
        dec->ref_seenhash = NULL;
    }
    if (dec->copy_strings) {
        PTABLE_free(dec->copy_strings);
        dec->copy_strings = NULL;
        SvREFCNT_dec(dec->copy_strings_av);
        dec->copy_strings_av = NULL;
    }
    if (dec->ref_stashes) {
        PTABLE_free(dec->ref_stashes);
        PTABLE_free(dec->ref_bless_av);
    }
    if (dec->weakref_av) {
        SvREFCNT_dec(dec->weakref_av);
        dec->weakref_av = NULL;
    }
    if (dec->ref_thawhash)
        PTABLE_free(dec->ref_thawhash);
    if (dec->thaw_av) {
        SvREFCNT_dec(dec->thaw_av);
        dec->thaw_av = NULL;
    }
    if (dec->alias_cache)
        SvREFCNT_dec(dec->alias_cache);
    if (dec->thaw_allow_hash) {
        SvREFCNT_dec((SV*)dec->thaw_allow_hash);
        dec->thaw_allow_hash = NULL;
    }
    if (dec->thaw_allow_cb) {
        SvREFCNT_dec(dec->thaw_allow_cb);
        dec->thaw_allow_cb = NULL;
    }
    if (dec->allow_hash) {
        SvREFCNT_dec((SV*)dec->allow_hash);
        dec->allow_hash = NULL;
    }
    if (dec->allow_cb) {
        SvREFCNT_dec(dec->allow_cb);
        dec->allow_cb = NULL;
    }
    if (dec->track_classes) {
        SvREFCNT_dec((SV*)dec->track_classes);
        dec->track_classes = NULL;
    }
    Safefree(dec);
}

/* This is fired when we exit the Perl pseudo-block.
 * It frees our decoder and all. Put decoder-level cleanup
 * logic here so that we can simply use croak/longjmp for
 * exception handling. Makes life vastly easier!
 */
void
srl_decoder_destructor_hook(pTHX_ void *p)
{
    srl_decoder_t *dec = (srl_decoder_t *)p;

    /* Only free decoder if not for reuse */
    if (!SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REUSE)) {
        srl_destroy_decoder(aTHX_ dec);
    }
    else {
        /* Clear instead - decoder reused */
        srl_clear_decoder(aTHX_ dec);
    }
}

/* Caller-supplied output scalars may already hold a value: a string
 * (possibly copy-on-write), a reference, an object. The value readers
 * expect a fresh scalar and write into it directly, so reset it the way
 * an assignment would. That releases a previous referent (running its
 * DESTROY), drops old string buffers and flags, and refuses read-only
 * destinations such as a literal undef argument. Fresh mortals are
 * untouched. Must run after an input that aliases one of the outputs has
 * been copied, and before srl_begin_decoding() sets up the input buffer:
 * a DESTROY run by the reset may modify or free the input scalar's
 * string, so the buffer must only be captured afterwards. */
SRL_STATIC_INLINE void
srl_reset_output_sv(pTHX_ SV *into)
{
    if (!into)
        return;
    if (SvREADONLY(into))
        croak("%s", PL_no_modify);
    /* Assigning undef to a glob warns before the later type check runs. */
    if (SvTYPE(into) == SVt_PVGV)
        croak("Sereal: Error: cannot decode into a GLOB");
    /* Perl 5.24's sv_setsv() can mortalize the old referent instead of
     * releasing it immediately. Run a strong referent's DESTROY now,
     * before capturing the input buffer, on every supported Perl. Weak
     * references do not own their referents and need only the reset below. */
    if (SvROK(into) && !SvWEAKREF(into))
        sv_unref_flags(into, SV_IMMEDIATE_UNREF);
    if (SvTYPE(into) != SVt_NULL || SvOK(into))
        sv_setsv(into, &PL_sv_undef);
    /* Assignment turns a regexp copy back into a plain scalar; anything
     * still not one (an array, hash, code or compiled regexp body) would
     * be written through by the value readers. */
    if (expect_false( SvTYPE(into) > SVt_PVMG ))
        croak("Sereal: Error: cannot decode into a %s", sv_reftype(into, 0));
}

/* Logic shared by the various decoder entry points. */
SRL_STATIC_INLINE void
srl_decode_into_internal(pTHX_ srl_decoder_t *origdec, SV *src, SV *header_into, SV *body_into, UV start_offset)
{
    srl_decoder_t *dec;
    int aliased;

    assert(origdec != NULL);
    /* Resetting either output can run DESTROY and remove the last owning
     * reference to any of these scalars. Retain the arguments before that
     * happens; capture the input PV only after the resets, as before. */
    SvREFCNT_inc_simple_void_NN(src);
    SAVEFREESV(src);
    if (header_into) {
        SvREFCNT_inc_simple_void_NN(header_into);
        SAVEFREESV(header_into);
    }
    if (body_into) {
        SvREFCNT_inc_simple_void_NN(body_into);
        SAVEFREESV(body_into);
    }
    aliased = (src == body_into || src == header_into);
    if (expect_false( SRL_DEC_HAVE_OPTION(origdec, SRL_F_DECODER_DESTRUCTIVE_INCREMENTAL)
                      && aliased ))
        /* No input buffer is set up yet (origdec's may be NULL), so report
         * offset 1 directly as SRL_RDR_ERROR() would for a fresh buffer. */
        croak(SRL_RDR_BASE_ERROR_FORMAT("%s"),
            "Incremental decode input and output must be different scalars",
            (UV)1, __FILE__, __LINE__);
    /* Copy an aliased input and reset the outputs before the input buffer
     * is captured; see srl_reset_output_sv(). */
    if (aliased)
        src = sv_2mortal(newSVsv(src));
    srl_reset_output_sv(aTHX_ header_into);
    srl_reset_output_sv(aTHX_ body_into);
    dec = srl_begin_decoding(aTHX_ origdec, src, start_offset, 0);
    srl_read_header(aTHX_ dec, header_into);
    /* Header user data may have run callbacks (THAW, thaw_allow_classes,
     * DESTROY) that modified the input; the body is read from it next. */
    srl_assert_input_unchanged(aTHX_ dec);
    if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DECOMPRESS_SNAPPY) )) {
        dec->bytes_consumed = srl_decompress_body_snappy(aTHX_ dec->pbuf, dec->encoding_flags, NULL, dec->max_uncompressed_size);
        origdec->bytes_consumed = dec->bytes_consumed;
    } else if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DECOMPRESS_ZLIB) )) {
        dec->bytes_consumed = srl_decompress_body_zlib(aTHX_ dec->pbuf, NULL, dec->max_uncompressed_size);
        origdec->bytes_consumed = dec->bytes_consumed;
    } else if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DECOMPRESS_ZSTD) )) {
        dec->bytes_consumed = srl_decompress_body_zstd_ctx(aTHX_ dec->pbuf, NULL, dec->max_uncompressed_size,
            SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REUSE) ? &dec->zstd_dctx : NULL);
        origdec->bytes_consumed = dec->bytes_consumed;
    }

    /* this function *MUST* be called right after srl_decompress* functions */
    SRL_RDR_UPDATE_BODY_POS(dec->pbuf, dec->proto_version);
    dec->min_backref_offset = (UV)(dec->buf.pos - dec->buf.body_pos);

    srl_read_declarations(aTHX_ dec->pbuf, dec->proto_version,
        SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_ALLOW_UNKNOWN_LONG_DOUBLE) != 0);
    dec->min_backref_offset = (UV)(dec->buf.pos - dec->buf.body_pos);

    /* The actual document body deserialization: */
    srl_read_single_value(aTHX_ dec, body_into, NULL);
    if (dec->proto_version >= 7 && SRL_RDR_SPACE_LEFT(dec->pbuf) >= 2
        && ((*dec->buf.pos & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_EXTEND)
        && dec->buf.pos[1] == SRL_EXT_DECLARE)
        SRL_RDR_ERROR(dec->pbuf, "Declaration outside document prefix");
    if (expect_false(SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE))) {
        srl_finalize_structure(aTHX_ dec);
    }

    /* If we aren't reading from a decompressed buffer we have to remember the number
     * of bytes used for the user to query. */
    if (dec->bytes_consumed == 0) {
        dec->bytes_consumed = dec->buf.pos - dec->buf.start;
        origdec->bytes_consumed = dec->bytes_consumed;
    }

    if (expect_false(dec->packet_has_checksum
                     && dec->bytes_consumed != dec->checksummed_packet_length))
        SRL_RDR_ERRORf2(dec->pbuf,
            "Checksummed Sereal payload length mismatch (%"UVuf" bytes consumed, packet length is %"UVuf" bytes)",
            dec->bytes_consumed, dec->checksummed_packet_length);

    if (SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DESTRUCTIVE_INCREMENTAL)) {
        STRLEN len;
        char *pv = SvPVbyte(src, len);
        if (start_offset > len || dec->bytes_consumed > len - start_offset)
            SRL_RDR_ERROR(dec->pbuf, "Consumed bytes exceed incremental input length");
        sv_chop(src, pv + start_offset + dec->bytes_consumed);
    }

    srl_clear_decoder(aTHX_ dec);
}

/* This is the main routine to deserialize just the header of a document. */
SV *
srl_decode_header_into(pTHX_ srl_decoder_t *origdec, SV *src, SV* header_into, UV start_offset)
{
    srl_decoder_t *dec;
    assert(origdec != NULL);
    SvREFCNT_inc_simple_void_NN(src);
    SAVEFREESV(src);
    if (header_into) {
        SvREFCNT_inc_simple_void_NN(header_into);
        SAVEFREESV(header_into);
    }
    if (header_into == NULL) {
        header_into = sv_newmortal();
    }
    else {
        /* Copy an aliased input and reset the output before the input
         * buffer is captured; see srl_reset_output_sv(). */
        if (src == header_into)
            src = sv_2mortal(newSVsv(src));
        srl_reset_output_sv(aTHX_ header_into);
    }
    dec = srl_begin_decoding(aTHX_ origdec, src, start_offset, 0);
    srl_read_header(aTHX_ dec, header_into);
    return header_into;
}

/* this SHOULD be newSV_type(SVt_NULL) but newSV(0) is faster :-( */
#if 1
#define FRESH_SV() newSV(0)
#else
#define FRESH_SV() newSV_type(SVt_NULL);
#endif

/* This is the main routine to deserialize a Sereal document
 * w/o data in header. */
SV *
srl_decode_into(pTHX_ srl_decoder_t *dec, SV *src, SV* body_into, UV start_offset)
{
    if (expect_true(!body_into))
        body_into= sv_2mortal(FRESH_SV());
    srl_decode_into_internal(aTHX_ dec, src, NULL, body_into, start_offset);
    return body_into;
}

/* This is the main routine to deserialize Sereal document body
 * and header all at once. */
void
srl_decode_all_into(pTHX_ srl_decoder_t *dec, SV *src, SV *header_into, SV *body_into, UV start_offset)
{
    assert(header_into != NULL);
    assert(body_into != NULL);
    (void)srl_decode_into_internal(aTHX_ dec, src, header_into, body_into, start_offset);
}


/* TOP LEVEL PRIVATE ROUTINES */

SRL_STATIC_INLINE void
srl_clear_decoder(pTHX_ srl_decoder_t *dec)
{
    /* Nothing to clean up unless a decode has begun. Keyed on DIRTY rather than
     * on buf.start == buf.end: every site that clears DIRTY also clears the
     * buffer, so this still returns early wherever the buffer test did, and it
     * no longer skips the cleanup for an empty input, where the buffer is
     * legitimately empty while a decode is in progress. */
    if (!SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DIRTY))
        return;

    srl_clear_decoder_body_state(aTHX_ dec);
    SRL_DEC_RESET_VOLATILE_FLAGS(dec);
    dec->buf.body_pos = dec->buf.start = dec->buf.end = dec->buf.pos = dec->save_pos = NULL;
}

void
srl_clear_decoder_body_state(pTHX_ srl_decoder_t *dec)
{
    SRL_DEC_UNSET_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE);

    if (dec->weakref_av)
        av_clear(dec->weakref_av);

    if (dec->ref_seenhash)
        PTABLE_clear(dec->ref_seenhash);
    if (dec->copy_strings) {
        PTABLE_clear(dec->copy_strings);
        av_clear(dec->copy_strings_av);
    }
    if (dec->ref_stashes) {
        PTABLE_clear(dec->ref_stashes);
        PTABLE_clear(dec->ref_bless_av);
    }

    srl_clear_thaw_state(aTHX_ dec);

    dec->recursion_depth = 0;
    dec->owed_bytes = 0;
}

/* Discard the pending frozen-object bookkeeping.
 *
 * thaw_av holds the frozen items awaiting a THAW call, and ref_thawhash maps the
 * address of each frozen item's argument AV to its class stash (see the
 * PTABLE_store in srl_read_frozen_object). Both are consumed by
 * srl_finalize_structure, which frees those argument AVs as it goes.
 *
 * Neither may survive into another document. An entry left in ref_thawhash is
 * keyed on an address perl is free to recycle, so a later PTABLE_find can match
 * an unrelated AV and hand back a stale class stash -- or a mortal info AV that
 * died documents ago. An item left in thaw_av gets thawed as part of the *next*
 * document, operating on an SV that belongs to the previous one.
 *
 * Both happen in practice when a decode dies before reaching finalize, e.g. on a
 * truncated document: srl_read_frozen_object has already pushed onto thaw_av by
 * the time the buffer runs out. */
SRL_STATIC_INLINE void
srl_clear_thaw_state(pTHX_ srl_decoder_t *dec)
{
    if (dec->ref_thawhash)
        PTABLE_clear(dec->ref_thawhash);
    if (dec->thaw_av)
        av_clear(dec->thaw_av);
}

SRL_STATIC_INLINE srl_decoder_t *
srl_begin_decoding(pTHX_ srl_decoder_t *dec, SV *src, UV start_offset, int copy_input)
{
    STRLEN len;
    unsigned char *tmp;

    /* Check whether decoder is in use and create a new one on the
     * fly if necessary. Should only happen in edge cases such as
     * a THAW hook calling back into the same decoder. */
    if (SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DIRTY)) {
        srl_decoder_t * const proto = dec;
        dec = srl_build_decoder_struct_alike(aTHX_ proto);
        SRL_DEC_UNSET_OPTION(dec, SRL_F_DECODER_REUSE);
    }
    /* After the copy above, so a THAW hook reusing this object sizes the
     * copy it gets, not the decoder still running above it. */
    srl_refresh_stack_limit(dec->default_recursion_depth, dec->recursion_stack,
                            &dec->max_recursion_depth);

    /* Needs to be before setting DIRTY because DIRTY is volatile. */
    SRL_DEC_RESET_VOLATILE_FLAGS(dec);

    /* Set to being in use. */;
    SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_DIRTY);

    /* Start from a clean slate regardless of how the previous decode on this
     * decoder ended. Leftover frozen-object state is not merely stale, it is a
     * use-after-free waiting to happen (see srl_clear_thaw_state). Kept as a
     * belt-and-braces reset: srl_clear_decoder() used to be able to skip the
     * cleanup on the way out, and while its guard no longer does that, every
     * decode goes through here and this is the cheaper place to be sure. */
    srl_clear_thaw_state(aTHX_ dec);

    /* Register our structure for cleanup when the current scope is left. The
     * entry holds a raw pointer with no reference to the Perl object that may
     * own the struct, so callers must ensure the scope it lands on ends before
     * that object can be released -- see the ENTER/LEAVE in Decoder.xs. */
    SAVEDESTRUCTOR_X(&srl_decoder_destructor_hook, (void *)dec);

    /* Copy only when the API's output aliases its input, or when a UTF-8
     * downgrade must leave the caller's scalar alone. newSVsv does not steal
     * the PV of a temporary input (unlike sv_mortalcopy on newer Perls).
     * Application callbacks must not modify input during decoding. */
    if (copy_input || (SvUTF8(src)
            && !SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_DESTRUCTIVE_INCREMENTAL)))
        src = sv_2mortal(newSVsv(src));
    if (SvUTF8(src))
        sv_utf8_downgrade(src, 0);

    /* Hold a reference to the input for the duration of the decode:
     * resetting an output scalar or application code running inside a
     * callback must not be able to free the scalar we are reading. */
    SvREFCNT_inc_simple_void_NN(src);
    SAVEFREESV(src);

    tmp = (unsigned char*)SvPV(src, len);
    if (expect_false( start_offset > len )) {
        /* dec->buf is not set up for this input yet, so report offset 1
         * directly as SRL_RDR_ERROR() would for a fresh buffer. */
        croak(SRL_RDR_BASE_ERROR_FORMAT("Start offset %"UVuf" is beyond input string length %"UVuf),
            (UV)start_offset, (UV)len, (UV)1, __FILE__, __LINE__);
    }
    /* Only track the input when the buffer is its own PV (not, say, the
     * result of an overloaded stringification held elsewhere). */
    dec->input_sv = (SvPOKp(src) && (unsigned char *)SvPVX(src) == tmp) ? src : NULL;
    dec->input_start = tmp;
    dec->input_len = len;
    dec->buf.start= dec->buf.pos= tmp + start_offset;
    dec->buf.end= dec->buf.start + len - start_offset;
    dec->packet_has_checksum = 0;
    dec->checksummed_packet_length = 0;
    dec->checksummed_payload = NULL;
    SRL_RDR_SET_BODY_POS(dec->pbuf, dec->buf.start);
    dec->bytes_consumed = 0;

    return dec;
}

IV
srl_validate_header_version_pv_len(pTHX_ char *strdata, STRLEN len)
{
    return srl_validate_header_version(aTHX_ (srl_reader_char_ptr) strdata, len);
}

SRL_STATIC_INLINE U32
srl_read_u32_le(const U8 *p)
{
    return ((U32)p[0])       | ((U32)p[1] << 8)  |
           ((U32)p[2] << 16) | ((U32)p[3] << 24);
}

SRL_STATIC_INLINE void
srl_process_checksum_envelope(pTHX_ srl_decoder_t *dec)
{
    srl_reader_buffer_t *buf = dec->pbuf;
    srl_checksum_envelope_t envelope;
    srl_read_checksum_envelope(aTHX_ buf, &envelope);
    srl_checksum_apply_policy(aTHX_ buf, &envelope, &dec->checksum);

    dec->checksummed_packet_length = (UV)((envelope.payload - buf->start) + envelope.payload_len);
    dec->checksummed_payload = envelope.payload;
    buf->pos = (U8 *)envelope.payload;
    buf->end = (U8 *)envelope.payload + envelope.payload_len;
}

/* Inspect framing only: no decoder construction, decompression, callbacks,
 * policy-dependent fallback, or changes to the supplied packet. */
SRL_STATIC_INLINE int
srl_inspect_checksum(pTHX_ SV *src, UV offset, srl_reader_buffer_t *buf, srl_checksum_envelope_t *envelope)
{
    STRLEN len;
    char *bytes;
    IV header;
    U8 version, encoding;
    UV suffix_len;
    SvGETMAGIC(src);
    if (SvROK(src))
        croak("Cannot inspect a reference as a Sereal packet");
    bytes = SvPVbyte(src, len);
    if (offset > len)
        croak("Sereal checksum offset is outside the input");
    SRL_RDR_CLEAR(buf);
    buf->start = buf->pos = (U8 *)bytes + offset;
    buf->end = (U8 *)bytes + len;
    header = srl_validate_header_version(aTHX_ buf->pos, (STRLEN)SRL_RDR_SPACE_LEFT(buf));
    if (header < 1)
        SRL_RDR_ERROR(buf, "Bad Sereal header while inspecting checksum");
    version = (U8)header & SRL_PROTOCOL_VERSION_MASK;
    encoding = (U8)header & SRL_PROTOCOL_ENCODING_BASE_MASK;
    if (version > SRL_PROTOCOL_VERSION)
        SRL_RDR_ERRORf1(buf, "Unsupported Sereal protocol version %u", version);
    if (encoding > SRL_PROTOCOL_ENCODING_ZSTD)
        SRL_RDR_ERROR(buf, "Unknown Sereal encoding while inspecting checksum");
    if (((U8)header & SRL_PROTOCOL_ENCODING_CHECKSUM) && version < 6)
        SRL_RDR_ERROR(buf, "Checksummed Sereal documents require protocol version 6 or later");
    if ((encoding == SRL_PROTOCOL_ENCODING_SNAPPY && version >= 2
            && !((U8)header & SRL_PROTOCOL_ENCODING_CHECKSUM))
            || (encoding == SRL_PROTOCOL_ENCODING_ZLIB && version < 3)
            || (encoding == SRL_PROTOCOL_ENCODING_ZSTD && version < 4))
        SRL_RDR_ERROR(buf, "Sereal compression is not supported by this protocol version");
    buf->pos += 5;
    suffix_len = srl_read_varint_uv(aTHX_ buf);
    if (suffix_len > (UV)SRL_RDR_SPACE_LEFT(buf))
        SRL_RDR_ERROR(buf, "Sereal header suffix exceeds the available input");
    buf->pos += suffix_len;
    if (!((U8)header & SRL_PROTOCOL_ENCODING_CHECKSUM))
        return 0;
    srl_read_checksum_envelope(aTHX_ buf, envelope);
    return 1;
}

SV *
srl_get_sereal_checksum(pTHX_ SV *src, UV offset)
{
    srl_reader_buffer_t buf;
    srl_checksum_envelope_t envelope;
    if (!srl_inspect_checksum(aTHX_ src, offset, &buf, &envelope))
        return newSV(0);
    return newSVpvn((const char *)envelope.tag, envelope.tag_len);
}

int
srl_validate_sereal_checksum(pTHX_ SV *src, SV *key, UV offset)
{
    srl_reader_buffer_t buf;
    srl_checksum_envelope_t envelope;
    STRLEN key_len;
    U8 key_bytes[16];
    int has_key = 0;
    /* Key FETCH/stringification can execute Perl code and mutate src. Resolve
     * it before retaining pointers into the packet, and copy the key bytes. */
    if (!key)
        key = srl_get_default_checksum_key(aTHX_ "Sereal::Decoder::DefaultKey");
    if (key) {
        SvGETMAGIC(key);
        if (SvOK(key)) {
            const U8 *bytes = (const U8 *)SvPVbyte(key, key_len);
            if (key_len != sizeof(key_bytes))
                croak("validate_sereal_checksum key must be exactly 16 bytes");
            Copy(bytes, key_bytes, sizeof(key_bytes), U8);
            has_key = 1;
        }
    }
    if (!srl_inspect_checksum(aTHX_ src, offset, &buf, &envelope))
        return 0;
    if (!srl_checksum_tag_length(envelope.checksum_type))
        SRL_RDR_ERRORf1(&buf, "Unsupported Sereal checksum type %u", envelope.checksum_type);
    if (!has_key)
        croak("validate_sereal_checksum requires a key or a defined Decoder or shared default checksum key");
    return srl_checksum_matches(aTHX_ &buf, &envelope, key_bytes);
}

/* Header user data is decoded and finalized (running THAW methods,
 * thaw_allow_classes callbacks and possibly DESTROY) before the body is
 * parsed, and the body is then read from the same input buffer. A callback
 * that modified the input scalar may have reallocated or freed that buffer,
 * so verify the PV pointer and length are unchanged before reading on.
 * Use SvPVX/SvCUR so that no magic is invoked. */
SRL_STATIC_INLINE void
srl_assert_input_unchanged(pTHX_ srl_decoder_t *dec)
{
    SV * const sv = dec->input_sv;
    if (sv == NULL)
        return;
    if (expect_false( !SvPOKp(sv)
                      || (const unsigned char *)SvPVX(sv) != dec->input_start
                      || SvCUR(sv) != dec->input_len ))
    {
        SRL_RDR_ERROR(dec->pbuf, "Sereal input scalar was modified by a callback during decoding");
    }
}

SRL_STATIC_INLINE void
srl_read_header(pTHX_ srl_decoder_t *dec, SV *header_user_data)
{
    UV header_len;
    IV proto_version_and_encoding_flags_int= srl_validate_header_version(aTHX_ dec->buf.pos, SRL_RDR_SPACE_LEFT(dec->pbuf));

    dec->buf.long_double_size = 0;
    if ( expect_false(proto_version_and_encoding_flags_int < 1) ) {
        if (proto_version_and_encoding_flags_int == 0)
            SRL_RDR_ERROR(dec->pbuf, "Bad Sereal header: It seems your document was accidentally UTF-8 encoded");
        else
            SRL_RDR_ERROR(dec->pbuf, "Bad Sereal header: Not a valid Sereal document.");
    }
    else {
        dec->buf.pos += 5;

        dec->proto_version  = (U8)(proto_version_and_encoding_flags_int & SRL_PROTOCOL_VERSION_MASK);
        dec->encoding_flags = (U8)(proto_version_and_encoding_flags_int & SRL_PROTOCOL_ENCODING_MASK);
        dec->packet_has_checksum = (dec->encoding_flags & SRL_PROTOCOL_ENCODING_CHECKSUM) != 0;
        dec->encoding_flags &= SRL_PROTOCOL_ENCODING_BASE_MASK;

        if (srl_checksum_required_mode(dec->checksum.policy) && !dec->packet_has_checksum)
            SRL_RDR_ERRORf1(dec->pbuf, "checksum_policy '%s' requires a checksummed packet",
                            srl_checksum_policy_name(dec->checksum.policy));

        if (expect_false(dec->packet_has_checksum && dec->proto_version < 6))
            SRL_RDR_ERROR(dec->pbuf, "Checksummed Sereal documents require protocol version 6 or later");
        if (expect_false( dec->proto_version == 1 ))
            SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_PROTOCOL_V1); /* compat mode */
        else if (expect_false( dec->proto_version > SRL_PROTOCOL_VERSION || dec->proto_version < 1 ))
            SRL_RDR_ERRORf1(dec->pbuf, "Unsupported Sereal protocol version %u", dec->proto_version);

        if (dec->encoding_flags == SRL_PROTOCOL_ENCODING_RAW) {
            /* no op */
        }
        else
        if (   dec->encoding_flags == SRL_PROTOCOL_ENCODING_SNAPPY
            || dec->encoding_flags == SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL)
        {
            if (dec->encoding_flags == SRL_PROTOCOL_ENCODING_SNAPPY
                && dec->proto_version >= 2 && !dec->packet_has_checksum)
                SRL_RDR_ERROR(dec->pbuf, "Non-incremental Snappy compression requires protocol version 1");
            if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_SNAPPY) )) {
                SRL_RDR_ERROR(dec->pbuf, "Sereal document is compressed with Snappy, "
                              "but this decoder is configured to refuse Snappy-compressed input.");
            }
            dec->flags |= SRL_F_DECODER_DECOMPRESS_SNAPPY;
        }
        else
        if (dec->encoding_flags == SRL_PROTOCOL_ENCODING_ZLIB)
        {
            if (dec->proto_version < 3)
                SRL_RDR_ERROR(dec->pbuf, "ZLIB compression requires protocol version 3 or later");
            if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_ZLIB) )) {
                SRL_RDR_ERROR(dec->pbuf, "Sereal document is compressed with ZLIB, "
                              "but this decoder is configured to refuse ZLIB-compressed input.");
            }
            dec->flags |= SRL_F_DECODER_DECOMPRESS_ZLIB;
        }
        else
        if (dec->encoding_flags == SRL_PROTOCOL_ENCODING_ZSTD)
        {
            if (dec->proto_version < 4)
                SRL_RDR_ERROR(dec->pbuf, "Zstd compression requires protocol version 4 or later");
            if (expect_false( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_ZSTD) )) {
                SRL_RDR_ERROR(dec->pbuf, "Sereal document is compressed with ZSTD, "
                              "but this decoder is configured to refuse ZSTD-compressed input.");
            }
            dec->flags |= SRL_F_DECODER_DECOMPRESS_ZSTD;
        }
        else
        {
            SRL_RDR_ERRORf1(dec->pbuf, "Sereal document encoded in an unknown format '%d'",
                            dec->encoding_flags >> SRL_PROTOCOL_VERSION_BITS);
        }

        /* Must do this via a temporary as it modifes dec->buf.pos itself */
        header_len= srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading header");

        if (dec->packet_has_checksum) {
            const U8 * const suffix_start = dec->buf.pos;
            SRL_RDR_ASSERT_SPACE(dec->pbuf, header_len, " while reading checksummed header suffix");
            dec->buf.pos += header_len;
            srl_process_checksum_envelope(aTHX_ dec);
            dec->buf.pos = suffix_start;
        }

        if (dec->proto_version > 1 && header_len) {
            /* We have a protocol V2+ extensible header:
             *  - 8bit bitfield
             *  - if lowest bit set, we have custom-header-user-data after the bitfield
             *  => Only read header user data if an SV* was passed in to fill. */

            U8 bitfield;

            SRL_RDR_ASSERT_SPACE(dec->pbuf, 1, " while reading header flags");

            bitfield = *(dec->buf.pos++);
            if (bitfield & SRL_PROTOCOL_HDR_USER_DATA && header_user_data != NULL) {
                const U8 * const packet_end = dec->buf.end;
                const U8 * const header_end = dec->buf.pos + (header_len - 1);

                /* Do an actual document body deserialization for the user data: */
                /* Keep this read within the declared header suffix. Otherwise a
                 * truncated metadata value can consume bytes from the main body. */
                dec->buf.end = header_end;
                SRL_RDR_UPDATE_BODY_POS(dec->pbuf, dec->proto_version);
                dec->min_backref_offset = (UV)(dec->buf.pos - dec->buf.body_pos);
                srl_read_single_value(aTHX_ dec, header_user_data, NULL);
                if (expect_false(SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE))) {
                    srl_finalize_structure(aTHX_ dec);
                }
                srl_clear_decoder_body_state(aTHX_ dec); /* clean up for the main body decode */
                dec->buf.end = packet_end;
                dec->buf.pos = header_end;
            }
            else {
                /* Either off in bitfield or no user data wanted, skip to end of header */
                SRL_RDR_ASSERT_SPACE(dec->pbuf, header_len - 1, " while reading header packet");
                dec->buf.pos += header_len - 1; /* header_len includes bitfield */
            }
        }
        else {
            /* Skip header since we don't have any defined header-content in this
             * protocol version. */
            dec->buf.pos += header_len;
        }

        if (dec->packet_has_checksum)
            dec->buf.pos = (srl_reader_char_ptr)dec->checksummed_payload;
    }
}

#define AV_PUSH(into_av, value_sv) STMT_START {     \
    av_push(into_av, value_sv);                     \
    SvREFCNT_inc(value_sv);                         \
} STMT_END

#define SAFE_NEW_AV(the_av) STMT_START {                            \
    the_av= newAV();                                                \
    if (!the_av)                                                    \
        croak("out of memory at %s line %d.", __FILE__, __LINE__);   \
} STMT_END

#define SAFE_PTABLE_NEW(the_ptr_table) STMT_START {                 \
    the_ptr_table= PTABLE_new();                                    \
    if (!the_ptr_table)                                             \
        croak("out of memory at %s line %d.", __FILE__, __LINE__);   \
} STMT_END



/* Fetch or register a reference to an already seen frozen object.
 * Called during deserialization (push=1) to handle duplicate references
 * to the same frozen object. Called during finalization (push=) to get
 * the data required to THAW the item, in this case the 'push' argument
 * is false.
 *
 * Returns as an SV * either an HV or an AV (NULL is theoretically
 * possibly also but should not occur in the current use). If an HV
 * then it is the class stash for the item looked up, if an AV then it
 * is a mortal array that contains a class stash as the first element,
 * along with the additional items that need to be fixed to point at the
 * unfrozen item. */
SRL_STATIC_INLINE SV *
srl_fetch_register_frozen_object(pTHX_ srl_decoder_t *dec, SV *item, const int push)
{
    if (dec->ref_thawhash) {
        PTABLE_ENTRY_t *tblent = PTABLE_find(dec->ref_thawhash, SvRV(item));
        if (tblent) {
            AV *info_av = (AV*)tblent->value;
            if (push) {
                if (SvTYPE((SV*)info_av) != SVt_PVAV) {
                    /* we have an HV* class_stash in the structure right now.
                     * so we have to upgrade this case to be an AV containing the
                     * class stash. */
                    HV *class_stash= (HV*)info_av;
                    SAFE_NEW_AV(info_av);
                    sv_2mortal((SV*)info_av);
                    AV_PUSH(info_av, (SV*)class_stash); /* push the old value into the array */
                    tblent->value= (void *)info_av; /* point the tblent at this new value */
                }
                /* add the item as a duplicate reference for fixups later */
                AV_PUSH(info_av, item);
            }
            return (SV*)info_av;
        }
    }
    return NULL;
}

/* Check one class against either allow-list. */
SRL_STATIC_INLINE int
srl_class_allowed(pTHX_ HV *allow_hash, SV *allow_cb, HV *class_stash)
{
    const char *classname;
    STRLEN classname_len;
    int is_utf8;

    if (!allow_hash && !allow_cb)
        return 1; /* no allow-list configured: allow everything */

    classname = HvNAME_get(class_stash);
    classname_len = HvNAMELEN_get(class_stash);
#if PERL_VERSION >= 16
    is_utf8 = HvNAMEUTF8(class_stash) ? 1 : 0;
#else
    is_utf8 = 0;
#endif

    if (allow_hash) {
        return hv_exists(allow_hash, classname,
                         is_utf8 ? -(I32)classname_len : (I32)classname_len) ? 1 : 0;
    }
    else {
        /* code ref predicate: $cb->($classname) */
        int allowed = 0;
        int count;
        SV *name_sv;
        dSP;

        ENTER;
        SAVETMPS;
        PUSHMARK(SP);
        name_sv = sv_2mortal(newSVpvn(classname, classname_len));
        if (is_utf8) SvUTF8_on(name_sv);
        XPUSHs(name_sv);
        PUTBACK;
        count = call_sv(allow_cb, G_SCALAR);
        SPAGAIN;
        if (count >= 1) {
            SV *res = POPs;
            allowed = SvTRUE(res) ? 1 : 0;
        }
        PUTBACK;
        FREETMPS;
        LEAVE;
        return allowed;
    }
}

/* Count object tags, not references to objects. class_entry may still be a
 * class-name scalar because ordinary blessing is deferred until finalize. */
SRL_STATIC_INLINE void
srl_track_class(pTHX_ srl_decoder_t *dec, SV *class_entry)
{
    const char *name;
    STRLEN len;
    int is_utf8;
    SV **count;
    if (!dec->track_classes)
        return;
    if (SvTYPE(class_entry) == SVt_PVHV) {
        HV *stash = (HV *)class_entry;
        name = HvNAME_get(stash);
        len = HvNAMELEN_get(stash);
#if PERL_VERSION >= 16
        is_utf8 = HvNAMEUTF8(stash) ? 1 : 0;
#else
        is_utf8 = 0;
#endif
    } else {
        name = SvPV(class_entry, len);
        is_utf8 = SvUTF8(class_entry) ? 1 : 0;
    }
    count = hv_fetch(dec->track_classes, name,
                     is_utf8 ? -(I32)len : (I32)len, 1);
    if (!count)
        croak("Could not update track_classes");
    sv_inc(*count);
}

/* Replace the complete value: THAW may return a scalar as well as a reference.
 * sv_setsv also releases old strong ownership or unregisters a weak backref. */
SRL_STATIC_INLINE void
srl_replace_thawed_object(pTHX_ SV *into, SV *replacement)
{
    const int readonly = SvREADONLY(into);
    const int weak = SvWEAKREF(into);
    SvREADONLY_off(into);
    /* A mortal return value must survive every fixup; normal sv_setsv can
     * steal a temporary's contents on the first assignment. */
    sv_setsv_flags(into, replacement, SV_GMAGIC|SV_NOSTEAL);
    if (weak && SvROK(into))
        sv_rvweaken(into);
    if (readonly)
        SvREADONLY_on(into);
}

SRL_STATIC_INLINE void
srl_finalize_structure(pTHX_ srl_decoder_t *dec)
{
    int nobless = SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NO_BLESS_OBJECTS);
    int nothaw = SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NO_THAW_OBJECTS);

    /* At this point the structure should be more or less reconstructed.
     * The main exception is objects that need to be blessed. We defer
     * this to as late as possible to avoid triggering DESTROY methods
     * as part of our deserialization. The blessed objects can be
     * divided into those which are frozen and thus require a call to
     * THAW, and those which only required a call to bless.
     *
     * We handle the simple case first, as the frozen form of an object
     * of one class might contain a simple object. In this case the
     * order we call bless doesn't matter.
     *
     * Once all the simple bless operations have been performed we thaw
     * the frozen items in LIFO order, replacing the referent of the
     * reference to the frozen form with the thawed replacement. We may
     * have to do this replacement operation multiple times if there are
     * multiple references to the same frozen object in the data
     * structure as the thaw operation occurs so late we cant use the
     * normal cache mechanism to handle multiple references.
     */

    if (dec->ref_stashes) {
        /* The iterator could be leaked on exceptions if not for PTABLE_FLAG_AUTOCLEAN. */
        PTABLE_ITER_t *it = PTABLE_iter_new_flags(dec->ref_stashes, PTABLE_FLAG_AUTOCLEAN);
        PTABLE_ENTRY_t *ent;

        /* On modern Perl, check every class before blessing any ordinary
         * object. The 5.8 workaround checked when it blessed during parsing. */
#if !USE_588_WORKAROUND
        if (!nobless && (dec->allow_hash || dec->allow_cb)) {
            while (NULL != (ent = PTABLE_iter_next(it))) {
                SV *class_entry = (SV *)ent->value;
                HV *stash;
                if (expect_false(!class_entry)) {
                    PTABLE_iter_free(it);
                    SRL_RDR_ERROR(dec->pbuf, "missing class entry!");
                }
                stash = SvTYPE(class_entry) == SVt_PVHV
                    ? (HV *)class_entry : gv_stashsv(class_entry, GV_ADD);
                if (!srl_class_allowed(aTHX_ dec->allow_hash, dec->allow_cb, stash)) {
                    PTABLE_iter_free(it);
                    SRL_RDR_ERRORf1(dec->pbuf,
                        "Object class '%s' is not in allow_classes", HvNAME(stash));
                }
            }
            PTABLE_iter_free(it);
            it = PTABLE_iter_new_flags(dec->ref_stashes, PTABLE_FLAG_AUTOCLEAN);
        }
#endif

        /* We have gotten here without error, so bless all the objects.
         * We defer to the end like this so that we only bless data structures
         * if the entire deserialization completes. */
        while ( NULL != (ent = PTABLE_iter_next(it)) ) {
            SV *class_entry = (SV *)ent->value; /* see srl_class_stash() */
            HV *stash = NULL;
            AV *ref_bless_av  = (AV *) PTABLE_fetch(dec->ref_bless_av, ent->key);
            SSize_t len;
            if (expect_false( !class_entry || !ref_bless_av )) {
                PTABLE_iter_free(it);
                SRL_RDR_ERROR(dec->pbuf, "missing stash or ref_bless_av!");
            }
            for( len= av_len(ref_bless_av) ; len >= 0 ; len-- ) {
                SV* obj= av_pop(ref_bless_av); /*note that av_pop does NOT refcnt dec the sv*/
                if (expect_false(!obj)) {
                    PTABLE_iter_free(it);
                    SRL_RDR_ERROR(dec->pbuf, "object missing from ref_bless_av array?");
                }
                /* Keep weak targets alive until blessing is finished. A weak
                 * target with refcount one is owned only by weakref_av and will
                 * disappear when that keepalive is released. Do not bless it
                 * (and thereby run DESTROY), or inspect an expired reference. */
                if (!SvROK(obj)
                        || (SvWEAKREF(obj) && SvREFCNT(SvRV(obj)) == 1)) {
                    SvREFCNT_dec(obj);
                    continue;
                }
                if (SvREFCNT(obj)>1) {
                    /* It is possible that someone handcrafts a hash with a key collision,
                     * which could trick us into effectively blessing an object and then
                     * calling DESTROY on it. So we track the refcount of the objects
                     * popped off the ref_bless_av, and only bless if their refcount *before*
                     * we refcount dec is higher than 1. If it is 1 then we just destroy the 
                     * object.
                     * */
#if USE_588_WORKAROUND
                    /* was blessed early, don't rebless */
#else
                    if (!nobless) {
                        if (!stash) {
                            /* updating the current entry's value is safe while iterating */
                            if (SvTYPE(class_entry) != SVt_PVHV)
                                ent->value = (void *)gv_stashsv(class_entry, GV_ADD);
                            stash = (HV *)ent->value;
                        }
                        if ( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_READONLY_FLAGS) && SvREADONLY(SvRV(obj))) {
                            /* the referenced scalar was readonly, temporary
                               set it rw to bless its reference */
                            SvREADONLY_off(SvRV(obj));
                            sv_bless(obj, stash);
                            SvREADONLY_on(SvRV(obj));
                        } else {
                            sv_bless(obj, stash);
                        }
                    }
#endif
                } else {
                    warn("Not blessing object that would be DESTROYed immediately. Malformed packet?");
                }
                SvREFCNT_dec(obj);
            }
        }
        PTABLE_iter_free(it);
    }
    /* Release temporary ownership only after surviving ordinary objects have
     * been blessed and their readonly flags restored. Weak-only targets were
     * deliberately left unblessed, so their release cannot invoke DESTROY. */
    if (dec->weakref_av)
        av_clear(dec->weakref_av);

    /* And finally after all the simple blessing is done we need to handle any FROZEN
     * objects by calling their THAW method. We have to do this last as their frozen
     * representation may contain simple objects created during the bless phase above.
     */
    if (dec->thaw_av) {
        SSize_t thaw_av_len= av_len(dec->thaw_av);
        HV *debug_class= NULL;

        /* Everything should be blessed now, so call thaw on each FROZEN
         * object in LIFO order. Each frozen object will have at least one
         * reference to it that must be fixed, there may be more if the same
         * object was referenced multiple times in the data structure.
         * For each item in thaw_av there should be a corresponding av with
         * the class stash and any additional items that need to be fixed
         * in it.
         */
        for ( ; thaw_av_len >= 0 ; thaw_av_len-- ) {
            /* Once popped, this ownership must also be released if a THAW
             * method or allow-list callback croaks before the loop ends. */
            SV *sv = sv_2mortal(av_pop(dec->thaw_av));
            HV *class_stash;
            AV *additional_refs= NULL;
            SSize_t fixups = 0;
            int thaw_this = 1; /* cleared if class is denied but fallback allowed */
            /* Releasing weakref_av can expire a weak-only frozen argument
             * array too. There is no object left to thaw in that case. */
            if (!SvROK(sv)) {
                continue;
            }
            class_stash = (HV*)srl_fetch_register_frozen_object(aTHX_ dec, sv, 0);
            if (expect_false(!class_stash)) {
                SRL_RDR_ERROR(dec->pbuf, "Missing class for frozen object");
            }
            if (SvTYPE(class_stash) == SVt_PVAV) {
                additional_refs = (AV*)class_stash;
                fixups = av_len(additional_refs); /* no +1 because we do it before the class_stash shift */
                class_stash = (HV *)av_shift((AV*)additional_refs);
                SvREFCNT_dec(class_stash);
            }
            /* Enforce the thaw allow-list (if any). A disallowed class either
             * croaks (default) or falls back to the raw-args behavior below. */
            if (!srl_class_allowed(aTHX_ dec->allow_hash, dec->allow_cb, class_stash)) {
                SRL_RDR_ERRORf1(dec->pbuf,
                    "Object class '%s' is not in allow_classes", HvNAME(class_stash));
            }
            if (!nothaw && !srl_class_allowed(aTHX_ dec->thaw_allow_hash, dec->thaw_allow_cb, class_stash)) {
                if (SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_THAW_DENY_RAW)) {
                    thaw_this = 0;
                } else {
                    SRL_RDR_ERRORf1(dec->pbuf,
                        "THAW not allowed for class '%s' (not in thaw_allow_classes)",
                        HvNAME(class_stash));
                }
            }
            if (nothaw || !thaw_this) {
                /* do not actually thaw. In order to make it easier to find these cases in a dump
                 * we push the class name into the AV, and then bless it into a special class
                 * private to the Sereal project. */
                char *classname = HvNAME(class_stash);
                AV *av= (AV*)SvRV(sv);
                const int readonly = SvREADONLY((SV*)av);
                SV *name_sv = newSVpvn(classname, strlen(classname));
                if (!debug_class) {
                    debug_class = gv_stashpvs("Sereal::Decoder::THAW_args",1);
                }
                if (dec->flags_readonly)
                    SvREADONLY_on(name_sv);
                SvREADONLY_off((SV*)av);
                av_push(av, name_sv);
                sv_bless(sv,debug_class);
                if (readonly)
                    SvREADONLY_on((SV*)av);
            } else {
                /* Keep the returned value alive until all weak and strong
                 * references have been replaced. */
                SV *replacement = srl_thaw_object(aTHX_ dec, class_stash, sv);
                srl_replace_thawed_object(aTHX_ sv, replacement);
                /* if there are any additional refs then stitch them in */
                for ( ; fixups > 0; fixups--) {
                    SV* into = sv_2mortal(av_pop(additional_refs));
                    srl_replace_thawed_object(aTHX_ into, replacement);
                }
            }
        }
    }
}


/* PRIVATE UTILITY FUNCTIONS */

SRL_STATIC_INLINE PTABLE_t *
srl_dec_get_ref_seenhash(srl_decoder_t *dec)
{
    if (expect_false(dec->ref_seenhash == NULL))
        dec->ref_seenhash = PTABLE_new();
    return dec->ref_seenhash;
}

SRL_STATIC_INLINE void
srl_track_sv(pTHX_ srl_decoder_t *dec, const U8 *track_pos, SV *sv)
{
    /* COPY creates a new value at its own offset. Re-reading its source
     * must neither replace an existing alias target nor register a key as
     * a value. The COPY tag's own tracking is handled before save_pos is set. */
    if (dec->save_pos)
        return;

    /* A run of PADs can have several tracked offsets for the same value.
     * Update all of them when aliasing replaces the destination scalar. */
    do {
        if (*track_pos & SRL_HDR_TRACK_FLAG)
            PTABLE_store(srl_dec_get_ref_seenhash(dec), (void *)(track_pos - dec->buf.body_pos), (void *)sv);
        if ((*track_pos & ~SRL_HDR_TRACK_FLAG) != SRL_HDR_PAD)
            break;
        ++track_pos;
    } while (track_pos < dec->buf.pos);
}


SRL_STATIC_INLINE SV *
srl_fetch_item(pTHX_ srl_decoder_t *dec, UV item, const char * const tag_name)
{
    SV *sv = dec->ref_seenhash
        ? (SV *)PTABLE_fetch(dec->ref_seenhash, (void *)item)
        : NULL;
#ifndef FOLLOW_REFERENCES_IF_NOT_STASHED
    if (expect_false( !sv )) {
        /*srl_ptable_debug_dump(aTHX_ dec->ref_seenhash);*/
        SRL_RDR_ERRORf2(dec->pbuf, "%s(%"UVuf") references an unknown item", tag_name, item);
    }
#endif
    return sv;
}

/****************************************************************************
 * PRIVATE WORKER SUBS FOR DEPARSING                                        *
 ****************************************************************************/
static SRL_NOINLINE void
srl_alias_iv(pTHX_ srl_decoder_t *dec, SV **container, const U8 *track_it, IV iv)
{
    SV *alias;
    SV **av_array= AvARRAY(dec->alias_cache);
    U32 ofs = iv + 16; /* we always cover from -16 up so we add 16 */

    assert( IS_IV_ALIAS(dec,iv) );

    if (!av_array[ofs] || av_array[ofs] == &PL_sv_undef) {
        alias= newSViv(iv);
        /* mark it as readonly so people dont try to modify it */
        SvREADONLY_on(alias);
        /* store it in the alias_cache array */
        av_array[ofs]= alias;
    } else {
        alias= av_array[ofs];
    }

    SvREFCNT_inc(alias);

    if (*container && *container != &PL_sv_undef)
        SvREFCNT_dec(*container);
    *container= alias;
    if (track_it)
        srl_track_sv(aTHX_ dec, track_it, alias);
}



SRL_STATIC_INLINE void
srl_setiv(pTHX_ srl_decoder_t *dec, SV *into, SV **container, const U8 *track_it, IV iv)
{
    if ( expect_false( container && IS_IV_ALIAS(dec,iv) )) {
        srl_alias_iv(aTHX_ dec, container, track_it, iv);
    } else {
        /* unroll sv_setiv() for the SVt_NULL case, which we will
         * see regularly - this wins about 35% speedup for us
         * but involve gratuitious intimacy with the internals.
         * */
#ifdef FAST_IV
        if ( SvTYPE(into) == SVt_NULL ) {
            /* XXX: dont need to do this, we are null already */
            /* SvFLAGS(into) &= ~SVTYPEMASK; */
            assert(
                (SVt_NULL == 0) &&
                ((SvFLAGS(into) & (SVTYPEMASK|SVf_OOK|SVf_OK|SVf_IVisUV|SVf_UTF8)) == 0)
            );
            SvANY(into) = (XPVIV*)((char*)&(into->sv_u.svu_iv) - STRUCT_OFFSET(XPVIV, xiv_iv));
            /* replace this: */
            /* SvIOK_only(into); */
            /* with this: */
            SvFLAGS(into) |= (SVt_IV | SVf_IOK | SVp_IOK);
            SvIV_set(into, iv);
        } else
#endif
        {
            sv_setiv(into, iv);
        }
    }
}

SRL_STATIC_INLINE void
srl_read_varint_into(pTHX_ srl_decoder_t *dec, SV* into, SV **container, const U8 *track_it)
{
    UV uv= srl_read_varint_uv(aTHX_ dec->pbuf);
    if (expect_true(uv <= (UV)IV_MAX)) {
        srl_setiv(aTHX_ dec, into, container, track_it, (IV)uv);
    } else {
        /* grr, this is ridiculous! */
        sv_setiv(into, 0);
        SvIsUV_on(into);
        SvUV_set(into, uv);
    }
}


SRL_STATIC_INLINE IV
srl_read_zigzag_iv(pTHX_ srl_decoder_t *dec)
{
    UV n= srl_read_varint_uv(aTHX_ dec->pbuf);
    IV i= (n >> 1) ^ (-(n & 1));
    return i;
}

SRL_STATIC_INLINE void
srl_read_zigzag_into(pTHX_ srl_decoder_t *dec, SV* into, SV **container, const U8 *track_it)
{
    srl_setiv(aTHX_ dec, into, container, track_it, srl_read_zigzag_iv(aTHX_ dec));
}

SRL_STATIC_INLINE IV
srl_read_neg_varint_iv(pTHX_ srl_decoder_t *dec)
{
    UV magnitude = srl_read_varint_uv(aTHX_ dec->pbuf);
    const UV iv_min_magnitude = (UV)IV_MAX + 1;
    if (expect_false(magnitude == 0 || magnitude > iv_min_magnitude)) {
        SRL_RDR_ERRORf1(dec->pbuf, "Invalid NEG_VARINT magnitude %"UVuf, magnitude);
    }
    if (expect_false(magnitude == iv_min_magnitude))
        return IV_MIN;
    return -(IV)magnitude;
}

SRL_STATIC_INLINE void
srl_read_neg_varint_into(pTHX_ srl_decoder_t *dec, SV* into, SV **container, const U8 *track_it)
{
    srl_setiv(aTHX_ dec, into, container, track_it, srl_read_neg_varint_iv(aTHX_ dec));
}


SRL_STATIC_INLINE void
srl_read_string(pTHX_ srl_decoder_t *dec, int is_utf8, SV* into)
{
    UV len= srl_read_varint_uv(aTHX_ dec->pbuf);
    /* Limit the maximum size of the string that we accept to whatever was configured */
    SRL_CHECK_MAX_STRING_LENGTH(dec, len, "string");
    SRL_RDR_ASSERT_SPACE(dec->pbuf, len, " while reading string");
    if (expect_false(is_utf8 && SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_VALIDATE_UTF8))) {
        /* checks for invalid byte sequences. */
        if (expect_false( len > 0 && !is_utf8_string((U8*)dec->buf.pos, len) )) {
            SRL_RDR_ERROR(dec->pbuf, "Invalid UTF8 byte sequence");
        }
    }
    sv_setpvn(into,(char *)dec->buf.pos,len);
    if (is_utf8) {
        SvUTF8_on(into);
    } else {
        SvUTF8_off(into);
    }
    dec->buf.pos+= len;
}

static SRL_NOINLINE void
srl_read_vstring(pTHX_ srl_decoder_t *dec, SV* into, int is_utf8)
{
    UV len = srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading extended VSTRING");
    SRL_CHECK_MAX_STRING_LENGTH(dec, len, "v-string spelling");
    SRL_RDR_ASSERT_SPACE(dec->pbuf, len, " while reading extended VSTRING payload");
    if (expect_false(len == 0 || len >= I32_MAX))
        SRL_RDR_ERROR(dec->pbuf, "Invalid extended VSTRING spelling length");
    (void)sv_grow(into, len + 1);
    {
        /* scan_vstring() can inspect the byte at its end pointer. Isolate
         * the spelling from subsequent tags and supply a terminating NUL. */
        SV * const spelling_sv = sv_2mortal(newSVpvn((const char *)dec->buf.pos, len));
        const char *spelling = SvPVX(spelling_sv);
        const char *spelling_end = spelling + len;
        const char *parsed = scan_vstring(spelling, spelling_end, into);
        if (expect_false(parsed != spelling_end))
            SRL_RDR_ERROR(dec->pbuf, "Invalid extended VSTRING spelling");
    }
    if (expect_false(!!SvUTF8(into) != !!is_utf8))
        SRL_RDR_ERROR(dec->pbuf, "VSTRING extension ID does not match the decoded string encoding");
    dec->buf.pos += len;
}

/* declare a union so that we are guaranteed the right alignment
 * rules - this is required for e.g. ARM */
union myfloat {
    U8 c[sizeof(long double)];
    float f;
    double d;
    long double ld;
#ifdef HAS_QUADMATH
    __float128 nv;
#endif
};

SRL_STATIC_INLINE int
srl_native_float_payload(srl_decoder_t *dec)
{
    if (dec->proto_version >= 7) return 0;
    if (SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_FLOAT_BYTEORDER_SET))
        return SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_USE_NATIVE_FLOATS) != 0;
    return 1;
}

/* Legacy packets carry no byte-order marker, so an explicit source order
 * comes from the caller's knowledge of the producer. Normalize that order
 * for the portable float readers. The override cannot affect v7 portable
 * values because those already have a defined little-endian wire order. */
SRL_STATIC_INLINE const U8 *
srl_ordered_float_payload(srl_decoder_t *dec, U8 *scratch, STRLEN len)
{
    STRLEN i;
    if (dec->proto_version < 7 && SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_BIG_ENDIAN_FLOATS)) {
        for (i = 0; i < len; i++) scratch[i] = dec->buf.pos[len - 1 - i];
        return scratch;
    }
    return dec->buf.pos;
}

/* Wire payloads may start at any byte offset. Copy into aligned storage
 * even on CPUs that support unaligned loads: a misaligned typed pointer
 * dereference is undefined in C. Constant-size copies can be optimized
 * into unaligned loads where the target supports them. */

SRL_STATIC_INLINE void
srl_read_float(pTHX_ srl_decoder_t *dec, SV* into)
{
    union myfloat val;
    U8 scratch[sizeof(float)];
    SRL_RDR_ASSERT_SPACE(dec->pbuf, sizeof(float), " while reading FLOAT");
    if (srl_native_float_payload(dec))
        Copy(dec->buf.pos,val.c,sizeof(float),U8);
    else
        srl_copy_float_little_endian(aTHX_ val.c, srl_ordered_float_payload(dec, scratch, sizeof(float)));
    sv_setnv(into, (NV)val.f);
    dec->buf.pos+= sizeof(float);
}

static SRL_NOINLINE void
srl_read_float_128(pTHX_ srl_decoder_t *dec, SV* into)
{
    U8 bytes[16], scratch[16];
    SRL_RDR_ASSERT_SPACE(dec->pbuf, 16, " while reading FLOAT_128");
    if (srl_native_float_payload(dec)) {
        /* Legacy quadmath used native byte order. */
        srl_copy_little_endian(bytes, dec->buf.pos, 16);
    } else {
        Copy(srl_ordered_float_payload(dec, scratch, 16), bytes, 16, U8);
    }
    sv_setnv(into, srl_binary128_to_nv(bytes));
    dec->buf.pos += 16;
}

SRL_STATIC_INLINE double
srl_read_double_val(pTHX_ srl_decoder_t *dec)
{
    union myfloat val;
    U8 scratch[sizeof(double)];
    SRL_RDR_ASSERT_SPACE(dec->pbuf, sizeof(double), " while reading DOUBLE");
    if (srl_native_float_payload(dec))
        Copy(dec->buf.pos, val.c, sizeof(double), U8);
    else
        srl_copy_double_little_endian(aTHX_ val.c, srl_ordered_float_payload(dec, scratch, sizeof(double)));
    dec->buf.pos += sizeof(double);
    return val.d;
}

SRL_STATIC_INLINE void
srl_read_double(pTHX_ srl_decoder_t *dec, SV* into)
{
    sv_setnv(into, (NV)srl_read_double_val(aTHX_ dec));
}


static SRL_NOINLINE void
srl_read_long_double(pTHX_ srl_decoder_t *dec, SV* into)
{
    union myfloat val;
    if (dec->proto_version >= 7 && !dec->buf.long_double_size)
        SRL_RDR_ERROR(dec->pbuf, "LONG_DOUBLE requires a declaration");
    SRL_RDR_ASSERT_SPACE(dec->pbuf, sizeof(long double), " while reading LONG_DOUBLE");
    if (dec->proto_version >= 7) {
        Copy(dec->buf.pos,val.c,sizeof(long double),U8);
    } else if (srl_native_float_payload(dec))
        Copy(dec->buf.pos,val.c,sizeof(long double),U8);
    else {
        U8 format = srl_native_long_double_format();
        STRLEN i, value_bytes = (format & 127) == SRL_LD_X87 ? 10 : sizeof(long double);
        int source_big = SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_BIG_ENDIAN_FLOATS) != 0;
        if (!format)
            SRL_RDR_ERROR(dec->pbuf, "Cannot override unknown legacy LONG_DOUBLE layout");
        Zero(val.c, sizeof(long double), U8);
        if (source_big == ((format & SRL_LD_BIG_ENDIAN) != 0))
            Copy(dec->buf.pos, val.c, value_bytes, U8);
        else
            for (i = 0; i < value_bytes; i++) val.c[i] = dec->buf.pos[value_bytes - 1 - i];
    }
    sv_setnv(into, (NV)val.ld);
    dec->buf.pos+= sizeof(long double);
}


SRL_STATIC_INLINE void
srl_slot_set_iv(pTHX_ srl_decoder_t *dec, SV **slot, IV iv)
{
    if (expect_false(IS_IV_ALIAS(dec, iv))) {
        srl_alias_iv(aTHX_ dec, slot, NULL, iv);
    } else {
        SV * const sv = newSViv(iv);
        if (expect_false(dec->flags_readonly))
            SvREADONLY_on(sv);
        *slot = sv;
    }
}

/* Decode untracked scalar leaf values directly into *slot without first
 * allocating an SVt_NULL placeholder. Caller ensures !at_max_depth. */
SRL_STATIC_INLINE int
srl_try_read_leaf_sv(pTHX_ srl_decoder_t *dec, SV **slot)
{
    U8 elem_tag;
    if (expect_false(SRL_RDR_DONE(dec->pbuf)))
        return 0;
    elem_tag = *dec->buf.pos;
    if (elem_tag <= SRL_HDR_NEG_HIGH) {
        const IV iv = (elem_tag <= SRL_HDR_POS_HIGH)
            ? (IV)elem_tag
            : (IV)elem_tag - 32;
        dec->buf.pos++;
        srl_slot_set_iv(aTHX_ dec, slot, iv);
        return 1;
    }
    if (elem_tag >= SRL_HDR_SHORT_BINARY_LOW
            && elem_tag <= SRL_HDR_SHORT_BINARY_HIGH) {
        const STRLEN slen = (STRLEN)SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(elem_tag);
        SV *sv;
        dec->buf.pos++;
        SRL_CHECK_MAX_STRING_LENGTH(dec, slen, "string");
        SRL_RDR_ASSERT_SPACE(dec->pbuf, slen, " while reading ascii string");
        sv = newSVpvn((const char *)dec->buf.pos, slen);
        dec->buf.pos += slen;
        if (expect_false(dec->flags_readonly))
            SvREADONLY_on(sv);
        *slot = sv;
        return 1;
    }
    switch (elem_tag) {
        case SRL_HDR_VARINT:
        {
            UV uv;
            dec->buf.pos++;
            uv = srl_read_varint_uv(aTHX_ dec->pbuf);
            if (expect_true(uv <= (UV)IV_MAX)) {
                srl_slot_set_iv(aTHX_ dec, slot, (IV)uv);
            } else {
                SV * const sv = newSVuv(uv);
                if (expect_false(dec->flags_readonly))
                    SvREADONLY_on(sv);
                *slot = sv;
            }
            return 1;
        }
        case SRL_HDR_DOUBLE:
        {
            SV *sv;
            dec->buf.pos++;
            sv = newSVnv((NV)srl_read_double_val(aTHX_ dec));
            if (expect_false(dec->flags_readonly))
                SvREADONLY_on(sv);
            *slot = sv;
            return 1;
        }
        case SRL_HDR_CANONICAL_UNDEF:
            if (expect_false(dec->proto_version < 3)) {
                dec->buf.pos++;
                SRL_RDR_ERROR(dec->pbuf, "CANONICAL_UNDEF tag requires protocol version 3 or later");
            }
            /* fall through */
        case SRL_HDR_UNDEF:
            dec->buf.pos++;
            if (SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_USE_UNDEF)) {
                *slot = &PL_sv_undef;
            } else {
                SV * const sv = FRESH_SV();
                if (expect_false(dec->flags_readonly))
                    SvREADONLY_on(sv);
                *slot = sv;
            }
            return 1;
        default:
            return 0;
    }
}

static SRL_NOINLINE void
srl_read_array(pTHX_ srl_decoder_t *dec, SV *into, U8 tag) {
    UV len;
    if (tag) {
        SV *referent= (SV *)newAV();
        len= tag & 15;
        SRL_sv_set_rv_to(into, referent);
        into= referent;
    } else {
        len= srl_read_varint_uv_count(aTHX_ dec->pbuf, " while reading ARRAY");
        (void)SvUPGRADE(into, SVt_PVAV);
    }

    /* Limit the maximum number of elements that we accept to whatever was configured */
    if (expect_false( dec->max_num_array_entries != 0 && len > dec->max_num_array_entries )) {
        SRL_RDR_ERRORf2(dec->pbuf, "Got input array with %u entries, but the configured maximum is just %u",
                (int)len, (int)dec->max_num_array_entries);
    } else if (len) {
        SV **av_array;
        SV **av_end;

        SRL_RDR_ASSERT_SPACE(dec->pbuf,len," while reading array contents, insufficient remaining tags for specified array size");
        /* Nested containers must fit in the same remaining input. */
        SRL_RDR_ASSERT_SPACE(dec->pbuf,len + dec->owed_bytes," while reading array contents, insufficient remaining tags for enclosing containers");

        /* make sure the array has room */
        av_extend((AV*)into, len-1);
        /* set the size */
        AvFILLp(into)= len - 1;

        av_array= AvARRAY((AV*)into);
        av_end= av_array + len;

        dec->owed_bytes += len;

        /* Match DEPTH_INCREMENT parity: if entering an element would exceed
         * max_recursion_depth, let srl_read_single_value handle it identically. */
        if (expect_false(dec->recursion_depth >= dec->max_recursion_depth)) {
            for ( ; av_array < av_end ; av_array++) {
                dec->owed_bytes--;
                *av_array = FRESH_SV();
                srl_read_single_value(aTHX_ dec, *av_array, av_array);
            }
            return;
        }

        for ( ; av_array < av_end ; av_array++) {
            dec->owed_bytes--;
            if (!srl_try_read_leaf_sv(aTHX_ dec, av_array)) {
                *av_array = FRESH_SV();
                srl_read_single_value(aTHX_ dec, *av_array, av_array);
            }
        }
    }
}

#ifndef HV_FETCH_LVALUE
#   define OLDHASH
#   define IS_LVALUE 1
#   define KEYLENTYPE IV
#else
#   define KEYLENTYPE STRLEN
#endif

#ifndef HvRITER_set
#   define HvRITER_set(sv,v) HvRITER(sv) = v
#endif

/* Escape a key for a single-quoted diagnostic. If the escaped form would
 * exceed limit, return limit + 1 without writing past the caller's buffer. */
SRL_STATIC_INLINE STRLEN
srl_escape_key_for_error(char *dst, const U8 *src, UV len, STRLEN limit)
{
    static const char hex[] = "0123456789ABCDEF";
    STRLEN escaped = 0;
    UV i;

    for (i = 0; i < len; i++) {
        const U8 c = src[i];
        STRLEN width = (c >= 0x20 && c <= 0x7E && c != '\\' && c != '\'') ? 1
                     : (c == '\\' || c == '\'') ? 2 : 4;
        if (width > limit - escaped)
            return limit + 1;
        if (dst) {
            if (width == 1) {
                dst[escaped] = (char)c;
            } else if (width == 2) {
                dst[escaped] = '\\';
                dst[escaped + 1] = (char)c;
            } else {
                dst[escaped] = '\\';
                dst[escaped + 1] = 'x';
                dst[escaped + 2] = hex[c >> 4];
                dst[escaped + 3] = hex[c & 0x0F];
            }
        }
        escaped += width;
    }
    if (dst)
        dst[escaped] = '\0';
    return escaped;
}

/* Out of line: its buffers would otherwise be part of every recursive
 * srl_read_hash frame and shrink the depth that fits on the C stack. */
SRL_NOINLINE static void
srl_croak_duplicate_key(pTHX_ srl_decoder_t *dec, const U8 *from, UV key_len_uv)
{
    char prefix[65], suffix[65], display[192], full_key[192];
    STRLEN full_key_len;
    int display_len;

    if (key_len_uv > 32) {
        STRLEN prefix_len = srl_escape_key_for_error(prefix, from, 16, 64);
        STRLEN suffix_len = srl_escape_key_for_error(suffix,
            from + key_len_uv - 16, 16, 64);

        display_len = my_snprintf(display, sizeof(display),
            "'%.*s' ... %"UVuf" bytes elided ... '%.*s'",
            (int)prefix_len, prefix, key_len_uv - 32,
            (int)suffix_len, suffix);
        if (expect_false(display_len < 0
                || (size_t)display_len >= sizeof(display)))
            SRL_RDR_ERROR(dec->pbuf, "duplicate key in hash");
        full_key_len = srl_escape_key_for_error(NULL, from,
            key_len_uv, (STRLEN)display_len - 2);
        if ((STRLEN)display_len < full_key_len + 2)
            SRL_RDR_ERRORf2(dec->pbuf,
                "duplicate key %.*s in hash",
                display_len, display);
    }
    full_key_len = srl_escape_key_for_error(full_key, from,
        key_len_uv, sizeof(full_key) - 3);
    if (expect_false(full_key_len >= sizeof(full_key) - 2))
        SRL_RDR_ERROR(dec->pbuf, "duplicate key in hash");
    display_len = my_snprintf(display, sizeof(display),
        "'%.*s'", (int)full_key_len, full_key);
    if (expect_false(display_len < 0
            || (size_t)display_len >= sizeof(display)))
        SRL_RDR_ERROR(dec->pbuf, "duplicate key in hash");
    SRL_RDR_ERRORf2(dec->pbuf,
        "duplicate key %.*s in hash", display_len, display);
}

static SRL_NOINLINE void
srl_read_hash(pTHX_ srl_decoder_t *dec, SV* into, U8 tag) {
    UV num_keys;
    if (tag) {
        SV *referent= (SV *)newHV();
        num_keys= tag & 15;
        SRL_sv_set_rv_to(into, referent);
        into= referent;
    } else {
        num_keys= srl_read_varint_uv_count(aTHX_ dec->pbuf, " while reading HASH");
        (void)SvUPGRADE(into, SVt_PVHV);
    }
    /* in some versions of Perl HvRITER() is not properly set on an upgrade SV
     * so we explicitly set it ourselves */
#ifdef FIXUP_RITER
    HvRITER_set(into,-1);
#endif

    /* Limit the maximum number of hash keys that we accept to whetever was configured */
    if (expect_false( dec->max_num_hash_entries != 0 && num_keys > dec->max_num_hash_entries )) {
        SRL_RDR_ERRORf2(dec->pbuf, "Got input hash with %u entries, but the configured maximum is just %u",
                (int)num_keys, (int)dec->max_num_hash_entries);
    }

    SRL_RDR_ASSERT_SPACE(dec->pbuf,num_keys*2," while reading hash contents, insufficient remaining tags for number of keys specified");
    SRL_RDR_ASSERT_SPACE(dec->pbuf,num_keys*2 + dec->owed_bytes," while reading hash contents, insufficient remaining tags for enclosing containers");

    HvSHAREKEYS_on(into); /* apparently required on older perls */

    hv_ksplit((HV *)into, num_keys); /* make sure we have enough room */
    /* NOTE: contents of hash are stored VALUE/KEY, reverse from normal perl
     * storage, this is because it simplifies the hash storage logic somewhat */
    dec->owed_bytes += num_keys * 2;
    {
#if !defined(OLDHASH) && defined(HV_FETCH_EMPTY_HE)
        const int at_max_depth = dec->recursion_depth >= dec->max_recursion_depth;
#endif
        for (; num_keys > 0 ; num_keys--) {
            const U8 *from;
            U8 key_tag;
            UV key_len_uv;
#ifndef OLDHASH
            U32 flags= 0;
#endif
            KEYLENTYPE key_len;
#if defined(OLDHASH) || !defined(HV_FETCH_EMPTY_HE)
            SV **fetched_sv;
            const UV keys_before = HvKEYS((HV *)into);
#endif

            dec->owed_bytes -= 2;
            SRL_RDR_ASSERT_SPACE(dec->pbuf,1," while reading key tag byte for HASH");
            key_tag= (*dec->buf.pos++)&127;
            if (IS_SRL_HDR_SHORT_BINARY(key_tag)) {
                key_len_uv= SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(key_tag);
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                key_len= (KEYLENTYPE)key_len_uv;
                SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading string/SHORT_BINARY key");
                from= dec->buf.pos;
                dec->buf.pos += key_len;
            } else if (key_tag == SRL_HDR_BINARY) {
                key_len_uv= srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading string/BINARY key");
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                key_len= (KEYLENTYPE)key_len_uv;
                SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading binary key");
                from= dec->buf.pos;
                dec->buf.pos += key_len;
            } else if (key_tag == SRL_HDR_STR_UTF8) {
                key_len_uv= srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading UTF8 key");
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                key_len= (KEYLENTYPE)key_len_uv;
                SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading string key");
                from= dec->buf.pos;
                dec->buf.pos += key_len;
#ifdef OLDHASH
                key_len= -key_len;
#else
                flags= HVhek_UTF8;
#endif
            } else if (key_tag == SRL_HDR_COPY) {
                const U8 *copytag_start = dec->buf.pos - 1;
                UV ofs= srl_read_backref_offset(aTHX_ dec, " while reading COPY tag");
                from= dec->buf.body_pos + ofs;
                key_tag= *from++ & ~SRL_HDR_TRACK_FLAG;
                if (IS_SRL_HDR_SHORT_BINARY(key_tag)) {
                    key_len_uv= SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(key_tag);
                    SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                    key_len= (KEYLENTYPE)key_len_uv;
                }
                else
                if (key_tag == SRL_HDR_BINARY) {
                    key_len_uv = S_read_varint_uv_length_char_ptr(
                        aTHX_ &from, copytag_start,
                        " while reading binary key via COPY"
                    );
                    SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                    key_len = (KEYLENTYPE)key_len_uv;
                }
                else
                if (key_tag == SRL_HDR_STR_UTF8) {
                    key_len_uv = S_read_varint_uv_length_char_ptr(
                        aTHX_ &from, copytag_start,
                        " while reading UTF8-encoded key via COPY"
                    );
                    SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "hash key");
                    key_len = (KEYLENTYPE)key_len_uv;
#ifdef OLDHASH
                    key_len= -key_len;
#else
                    flags= HVhek_UTF8;
#endif
                }
                else {
                    SRL_RDR_ERROR_BAD_COPY(dec->pbuf, SRL_HDR_HASH);
                }
                if (expect_false(from > copytag_start
                        || (UV)(copytag_start - from) < key_len_uv)) {
                    SRL_RDR_ERRORf2(dec->pbuf,
                        COPY_OFFSET_ERROR_FMT_PREFIX " while reading key", (UV)ofs, key_len_uv);
                }
            } else {
                SRL_RDR_ERROR_UNEXPECTED(dec->pbuf, key_tag, "a stringish type");
            }
            if (expect_false(SvREADONLY(into))) {
                SvREADONLY_off(into);
            }
#if !defined(OLDHASH) && defined(HV_FETCH_EMPTY_HE)
            {
                HE *he;
                /* Read a leaf value before its key goes in: the reader can
                 * croak, and the hash may belong to the caller (decode's
                 * output argument), so it must never hold a half-made
                 * entry. A failed leaf simply leaves its key out. */
                SV *leaf = NULL;
                const int have_leaf = expect_true(!at_max_depth)
                                   && srl_try_read_leaf_sv(aTHX_ dec, &leaf);
                he = (HE *)hv_common((HV *)into, NULL, (char *)from, key_len, flags,
                                     HV_FETCH_LVALUE|HV_FETCH_EMPTY_HE, NULL, 0);
                if (expect_false(!he || HeVAL(he) != NULL)) {
                    if (have_leaf)
                        SvREFCNT_dec(leaf);
                    if (!he)
                        SRL_RDR_ERROR_PANIC(dec->pbuf, "failed to hv_store");
                    srl_croak_duplicate_key(aTHX_ dec, from, key_len_uv);
                }
                if (have_leaf) {
                    HeVAL(he) = leaf;
                    continue;
                }
                HeVAL(he) = FRESH_SV();
                srl_read_single_value(aTHX_ dec, HeVAL(he), &HeVAL(he));
            }
#else
#ifdef OLDHASH
            fetched_sv= hv_fetch((HV *)into, (char *)from, key_len, IS_LVALUE);
#else
            fetched_sv= (SV **) hv_common((HV *)into, NULL, (char *)from, key_len, flags, HV_FETCH_LVALUE|HV_FETCH_JUST_SV, NULL, 0);
#endif
            if (expect_false( !fetched_sv )) {
                SRL_RDR_ERROR_PANIC(dec->pbuf, "failed to hv_store");
            }
            else
            if ( expect_false( (UV)HvKEYS((HV *)into) == keys_before ) ) {
                srl_croak_duplicate_key(aTHX_ dec, from, key_len_uv);
            }
            srl_read_single_value(aTHX_ dec, *fetched_sv, fetched_sv );
#endif
        }
    }
}

/* read reference to next thing */
SRL_STATIC_INLINE void
srl_read_refn(pTHX_ srl_decoder_t *dec, SV* into)
{
    SV *referent;
    U8 tag;
    SRL_RDR_ASSERT_SPACE(dec->pbuf, 1, " while reading REFN referent");
    tag= *(dec->buf.pos); /* Look ahead for special vars. */
    if (tag == SRL_HDR_TRUE) {
        dec->buf.pos++;
        referent= &PL_sv_yes;
    }
    else if (tag == SRL_HDR_FALSE) {
        dec->buf.pos++;
        referent= &PL_sv_no;
    }
    /*
     * Note the below is guarded by an option as we have use SRL_HDR_UNDEF
     * also to represent "any SV which is undef", and using to represent
     * true PL_sv_undef will break things.
     *
     * We need a new, different tag for true perl undef.
     *
     */
    else
    if (
        ( tag == SRL_HDR_CANONICAL_UNDEF )
        ||
        ( SRL_DEC_HAVE_OPTION(dec,SRL_F_DECODER_USE_UNDEF) && tag == SRL_HDR_UNDEF )
    ) {
        dec->buf.pos++;
        referent= &PL_sv_undef;
    }
    else {
        referent= FRESH_SV();
        SvTEMP_off(referent);
        tag = 0;
    }
    SRL_sv_set_rv_to(into, referent);
    if (!tag) {
        srl_read_single_value_ex(aTHX_ dec, referent, NULL, 1);
    }
}

#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
/* A REFP names its referent without the OBJECT that gave it its class.
 * An OBJECT can even bless an earlier value after the selected slice.
 * Index the first logical root once, without decoding its values. */
SRL_STATIC_INLINE void
srl_index_partial_objects(pTHX_ srl_decoder_t *dec)
{
    srl_reader_buffer_t scan = dec->buf;
    UV pending = 1;
    if (dec->partial_index->indexed) return;
    scan.pos = scan.body_start;
    scan.end = dec->partial_index->end;
    while (pending) {
        UV object = SRL_RDR_BODY_POS_OFS(&scan);
        U8 tag;
        UV children = srl_reader_scan_token(aTHX_ &scan, dec->proto_version, &tag);
        pending--;
        if (children > UV_MAX - pending)
            SRL_RDR_ERROR(&scan, "Container child count overflow");
        pending += children;
        if (tag == SRL_HDR_OBJECT || tag == SRL_HDR_OBJECTV ||
            tag == SRL_HDR_OBJECT_FREEZE || tag == SRL_HDR_OBJECTV_FREEZE) {
            srl_reader_buffer_t value = scan;
            int refn = 0;
            while (SRL_RDR_NOT_DONE(&value)) {
                U8 raw = *value.pos;
                U8 kind = raw & ~SRL_HDR_TRACK_FLAG;
                UV target = SRL_RDR_BODY_POS_OFS(&value);
                if (raw & SRL_HDR_TRACK_FLAG) {
                    if (!dec->partial_index->object_offsets) dec->partial_index->object_offsets = PTABLE_new();
                    PTABLE_store(dec->partial_index->object_offsets, INT2PTR(void *, target), INT2PTR(void *, object));
                }
                value.pos++;
                if (kind == SRL_HDR_PAD || (!refn && srl_reader_is_reference_prefix(kind))) continue;
                if (!refn && kind == SRL_HDR_REFN) {
                    refn = 1;
                    continue;
                }
                if (!refn && kind == SRL_HDR_REFP) {
                    target = srl_read_varint_uv_offset(aTHX_ &value, " while scanning a blessed reference");
                    if (!dec->partial_index->late_objects) dec->partial_index->late_objects = PTABLE_new();
                    PTABLE_store(dec->partial_index->late_objects, INT2PTR(void *, target), INT2PTR(void *, object));
                }
                break;
            }
        }
    }
    dec->partial_index->indexed = 1;
}
#endif

SRL_STATIC_INLINE SV *
srl_follow_refp_alias_reference(pTHX_ srl_decoder_t *dec, UV offset, int is_refn_referent)
{
    SV* into = sv_2mortal(FRESH_SV());
    srl_reader_char_ptr orig_pos = dec->buf.pos;
    srl_reader_char_ptr new_pos = dec->buf.body_pos + offset;
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    UV object = 0;
#endif

    if (new_pos >= orig_pos) {
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packed. Reference offset points forward!");
    }

#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    if (*new_pos & SRL_HDR_TRACK_FLAG) {
        srl_index_partial_objects(aTHX_ dec);
        if (dec->partial_index->object_offsets)
            object = PTR2UV(PTABLE_fetch(dec->partial_index->object_offsets, INT2PTR(void *, offset)));
        if (object && object < offset) {
            SV *target;
            dec->buf.pos = dec->buf.body_pos + object;
            srl_read_single_value(aTHX_ dec, into, NULL);
            dec->buf.pos = orig_pos;
            target = dec->ref_seenhash
                ? (SV *) PTABLE_fetch(dec->ref_seenhash, INT2PTR(void *, offset))
                : NULL;
            if (!target) SRL_RDR_ERROR(dec->pbuf, "Object did not define its tracked value");
            return target;
        }
    }
#endif
    /* Remember the target before reading it, as if it had been tracked:
     * a reference inside it to the same offset (a cycle) then finds it
     * instead of reading it again until the recursion limit, and so does
     * every later reference, which would otherwise read it again each
     * time (exponentially often for a chain of such references). */
    PTABLE_store(srl_dec_get_ref_seenhash(dec), (void *)offset, (void *)into);

    dec->buf.pos = new_pos;
    /* a REFP target is the referent of the original REFN, so it may be a
     * bare ARRAY or HASH tag; an ALIAS target never is */
    while (new_pos < dec->buf.end && (*new_pos & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_PAD)
        new_pos++;
    if (new_pos < dec->buf.end && (*new_pos & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_ALIAS) {
        AV *owner = (AV *)sv_2mortal((SV *)newAV());
        SV **slot = av_store(owner, 0, SvREFCNT_inc(into));
        srl_read_single_value_ex(aTHX_ dec, into, slot, is_refn_referent);
        into = *slot; /* decoding an alias replaces the containing slot */
        PTABLE_store(srl_dec_get_ref_seenhash(dec), (void *)offset, (void *)into);
    } else {
        srl_read_single_value_ex(aTHX_ dec, into, NULL, is_refn_referent);
    }
    dec->buf.pos = orig_pos;
    return into;
}

SRL_STATIC_INLINE AV *
srl_follow_objectv_reference(pTHX_ srl_decoder_t *dec, UV offset)
{
    AV *av= NULL;
    srl_reader_char_ptr orig_pos = dec->buf.pos;
    srl_reader_char_ptr new_pos = dec->buf.body_pos + offset;

    if (new_pos >= orig_pos) {
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packed. Reference offset points forward!");
    }

    SRL_ASSERT_REF_PTR_TABLES(dec); /* init dec->ref_stashes and dec->ref_bless_av */

    dec->buf.pos = new_pos;
    /* call srl_read_object() with read_class_name_only=1 */
    /* into and obj_tag are not used in this case */
    srl_read_object(aTHX_ dec, NULL, 0, 1);
    /* An out-of-slice class-name definition did not schedule the ordinary
     * OBJECT finalization that also finishes its later OBJECTV values. */
    SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE);
    av= (AV *)PTABLE_fetch(dec->ref_bless_av, (void *)offset);
    dec->buf.pos = orig_pos;
    return av;
}

/* reuse a reference to a previous item */
SRL_STATIC_INLINE void
srl_read_refp(pTHX_ srl_decoder_t *dec, SV* into)
{
    /* something we did before */
    UV ofs= srl_read_backref_offset(aTHX_ dec, " while reading REFP tag");
    SV *referent= srl_fetch_item(aTHX_ dec, ofs, "REFP");

#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    if (referent == NULL)
        referent = srl_follow_refp_alias_reference(aTHX_ dec, ofs, 1);
#endif

    (void)SvREFCNT_inc(referent);

    SRL_sv_set_rv_to(into, referent);

#if USE_588_WORKAROUND
    /* See 'define USE_588_WORKAROUND' above for a discussion of what this does. */
    if (SvOBJECT(referent)) {
        HV *stash = SvSTASH(referent);
        if (Gv_AMG(stash))
            SvAMAGIC_on(into);
    }
#endif
    srl_fetch_register_frozen_object(aTHX_ dec, into, 1);
}


SRL_STATIC_INLINE void
srl_read_weaken(pTHX_ srl_decoder_t *dec, SV* into)
{
    SV* referent;
    /* TODO This really just wants a subset of the states that srl_read_single_value covers, right?
     *      Optimization opportunity? Or robustness against invalid packets issue? */
    srl_read_single_value(aTHX_ dec, into, NULL);
    if (expect_false( !SvROK(into) ))
        SRL_RDR_ERROR(dec->pbuf, "WEAKEN op");
    referent= SvRV(into);
    /* we have to be careful to not allow the referent's refcount
     * to go to zero in the process of us weakening the ref.
     * For instance this may be aliased or reused later by a non-weakref
     * which will "fix" the refcount, however we need to be able to deserialize
     * in the opposite order, so if the referent's refcount is 1
     * we increment it and stuff it in the weakref_av before we call
     * sv_rvweaken(), right before we exit we clear any items from
     * that array, which does the REFCNT_dec for us, and everything
     * works out ok. */
    if (expect_true( SvREFCNT(referent)==1 )) {
        if (expect_false( !dec->weakref_av ))
            dec->weakref_av= newAV();
        av_push(dec->weakref_av, SvREFCNT_inc(referent));
        SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE);
    }

    /* If read-only reference, set to rw only to weaken it, otherwise "Modification of a read-only value attempted". */
    if ( SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_READONLY_FLAGS) && SvREADONLY(into)) {
        SvREADONLY_off(into);
        sv_rvweaken(into);
        SvREADONLY_on(into);
    } else {
        sv_rvweaken(into);
    }
}

/* dec->ref_stashes maps the offset of a class name to its stash, or to
 * the class name itself (a mortal string) while no package of that name
 * exists: reading a class name must not create a package, as that is
 * permanent. Returns the stash, creating the package if necessary. */
SRL_STATIC_INLINE HV *
srl_class_stash(pTHX_ srl_decoder_t *dec, UV pos, SV *class_entry)
{
    HV *stash;
    if (SvTYPE(class_entry) == SVt_PVHV)
        return (HV *)class_entry;
    stash= gv_stashsv(class_entry, GV_ADD);
    PTABLE_store(dec->ref_stashes, (void *)pos, (void *)stash);
    return stash;
}

/* With alias_smallint/alias_varint_under, small integers decode to
 * read-only scalars from dec->alias_cache, shared by every decode on this
 * decoder and its clones. A REFP can make one the referent of an OBJECT,
 * and blessing it (set_readonly lifts the read-only flag to do so) would
 * leave the shared integer blessed for later decodes. */
SRL_STATIC_INLINE void
srl_refuse_blessing_alias(pTHX_ srl_decoder_t *dec, SV *referent)
{
    if (dec->alias_cache && SvIOK(referent) && !SvIsUV(referent)
        && IS_IV_ALIAS(dec, SvIVX(referent))
        && AvARRAY(dec->alias_cache)[SvIVX(referent) + 16] == referent)
    {
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. Cannot bless a shared alias value");
    }
}

/* Perl changed qr// from a magical scalar to SVt_REGEXP. Check the
 * referent, not just the class name: a packet can claim any class. */
SRL_STATIC_INLINE int
srl_is_canonical_regexp_object(pTHX_ SV *value, SV *class_entry)
{
    const char *class_name;
    STRLEN class_len;

    if (!SvROK(value) || !class_entry)
        return 0;
#ifdef MODERN_REGEXP
    if (SvTYPE(SvRV(value)) != SVt_REGEXP)
        return 0;
#else
    if (SvTYPE(SvRV(value)) != SVt_PVMG ||
        !mg_find(SvRV(value), PERL_MAGIC_qr))
        return 0;
#endif
    if (SvTYPE(class_entry) == SVt_PVHV) {
        class_name = HvNAME_get((HV *)class_entry);
        class_len = HvNAMELEN_get((HV *)class_entry);
    } else {
        class_name = SvPV(class_entry, class_len);
    }
    return class_name && class_len == 6 && memEQ(class_name, "Regexp", 6);
}

SRL_STATIC_INLINE void
srl_read_objectv(pTHX_ srl_decoder_t *dec, SV* into, U8 obj_tag)
{
    AV *av= NULL;
    STRLEN ofs;

    if (expect_false( obj_tag == SRL_HDR_OBJECTV_FREEZE &&
            SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS) ))
        SRL_RDR_ERROR_REFUSE_OBJECT(dec->pbuf);

    ofs= srl_read_backref_offset(aTHX_ dec, " while reading OBJECTV(_FREEZE) classname");

    if (expect_false( !dec->ref_bless_av )) {
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
        SRL_ASSERT_REF_PTR_TABLES(dec); /* init dec->ref_stashes and dec->ref_bless_av */
#else
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. OBJECTV(_FREEZE) used without "
                      "preceding OBJECT(_FREEZE) to define classname");
#endif
    }

    av= (AV *)PTABLE_fetch(dec->ref_bless_av, (void *)ofs);
    if (expect_false( NULL == av )) {
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
        av = srl_follow_objectv_reference(aTHX_ dec, (UV) ofs);
        if (expect_false( NULL == av ))
#endif
            SRL_RDR_ERRORf1(dec->pbuf, "Corrupted packet. OBJECTV(_FREEZE) references unknown classname offset: %"UVuf, (UV)ofs);
    }

    {
        SV *class_entry = (SV *)PTABLE_fetch(dec->ref_stashes, (void *)ofs);
        if (expect_false(!class_entry))
            SRL_RDR_ERROR(dec->pbuf, "Missing class for OBJECTV(_FREEZE)");
        srl_track_class(aTHX_ dec, class_entry);
    }

    /* checking tag: SRL_HDR_OBJECTV_FREEZE or SRL_HDR_OBJECTV? */
    if (expect_false( obj_tag == SRL_HDR_OBJECTV_FREEZE )) {
        SV *class_entry= (SV *) PTABLE_fetch(dec->ref_stashes, (void *)ofs);
        if (expect_false( class_entry == NULL ))
            SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. OBJECTV(_FREEZE) used without "
                          "preceding OBJECT(_FREEZE) to define classname");
        srl_read_frozen_object(aTHX_ dec, srl_class_stash(aTHX_ dec, ofs, class_entry), into);
    } else {
        /* SRL_HDR_OBJECTV, not SRL_HDR_OBJECTV_FREEZE */
        /* now deparse the thing we are going to bless */
        srl_read_single_value(aTHX_ dec, into, NULL);

        if (expect_false(!SvROK(into)))
            SRL_RDR_ERROR(dec->pbuf, "OBJECT(V) must be followed by a reference");
        if (expect_false(SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS))) {
            SV *class_entry = (SV *)PTABLE_fetch(dec->ref_stashes, (void *)ofs);
            if (!srl_is_canonical_regexp_object(aTHX_ into, class_entry))
                SRL_RDR_ERROR_REFUSE_OBJECT(dec->pbuf);
        }
        srl_refuse_blessing_alias(aTHX_ dec, SvRV(into));

        /* and also stuff it into the av - we dont have to do any more book-keeping */
        av_push(av, SvREFCNT_inc(into));

#if USE_588_WORKAROUND
        {
            /* See 'define USE_588_WORKAROUND' above for a discussion of what this does. */
            SV *class_entry= PTABLE_fetch(dec->ref_stashes, (void *)ofs);
            if (expect_false( class_entry == NULL ))
                SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. OBJECTV(_FREEZE) used without "
                              "preceding OBJECT(_FREEZE) to define classname");
            if (!SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NO_BLESS_OBJECTS)) {
                HV *stash = srl_class_stash(aTHX_ dec, ofs, class_entry);
                if (!srl_class_allowed(aTHX_ dec->allow_hash, dec->allow_cb, stash))
                    SRL_RDR_ERRORf1(dec->pbuf, "Object class '%s' is not in allow_classes", HvNAME(stash));
                sv_bless(into, stash);
            }
        }
#endif
    }

}

SRL_STATIC_INLINE void
srl_read_object(pTHX_ srl_decoder_t *dec, SV* into, U8 obj_tag, int read_class_name_only)
{
    SV *class_entry= NULL; /* stash or class name, see srl_class_stash() */
    AV *av= NULL;
    STRLEN storepos= 0;
    UV ofs= 0;
    UV key_len_uv= 0;
    I32 flags= GV_ADD;
    U8 tag;
    U32 key_len = 0;
    const U8 *from = NULL;

    if (expect_false( obj_tag == SRL_HDR_OBJECT_FREEZE &&
            SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS) ))
        SRL_RDR_ERROR_REFUSE_OBJECT(dec->pbuf);

    /* Now find the class name - first check if this is a copy op
     * this is bit tricky, as we could have a copy of a raw string.
     * We could also have a copy of a previously mentioned class
     * name. We have to handle both, which leads to some non-linear
     * code flow in the below code. */
    SRL_RDR_ASSERT_SPACE(dec->pbuf,1," while reading classname tag");

    /* Now read the class name and cache it */
    storepos= SRL_RDR_BODY_POS_OFS(dec->pbuf);
    tag= *dec->buf.pos++;

    if (IS_SRL_HDR_SHORT_BINARY(tag)) {
        key_len_uv= SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag);
        SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
        key_len= (U32)key_len_uv;
        from= dec->buf.pos;
        SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading short binary");
        dec->buf.pos += key_len;
    }
    else
    if (tag == SRL_HDR_STR_UTF8) {
        key_len_uv= srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading UTF8 class name");
        SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
        if (expect_false((UV)(U32)key_len_uv != key_len_uv))
            SRL_RDR_ERROR(dec->pbuf, "Class name is too large for this platform");
        key_len= (U32)key_len_uv;
        flags = flags | SVf_UTF8;
        from= dec->buf.pos;
        SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading utf8 string");
        dec->buf.pos += key_len;
    }
    else
    if (tag == SRL_HDR_BINARY) {
        key_len_uv= srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading string/BINARY class name");
        SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
        if (expect_false((UV)(U32)key_len_uv != key_len_uv))
            SRL_RDR_ERROR(dec->pbuf, "Class name is too large for this platform");
        key_len= (U32)key_len_uv;
        from= dec->buf.pos;
        SRL_RDR_ASSERT_SPACE(dec->pbuf,key_len," while reading binary");
        dec->buf.pos += key_len;
    }
    else
    if (tag == SRL_HDR_COPY) {
        const U8 *copytag_start = dec->buf.pos - 1;
        ofs= srl_read_backref_offset(aTHX_ dec, " while reading COPY class name");
        storepos= ofs;
        /* if this string was seen before as part of a classname then we expect
         * a stash available below. However it might have been serialized as a key
         * or something like that, which would mean we don't have an entry in ref_stashes
         * anymore. So first we check if we have a stash. If we do, then we can avoid
         * some work. */
        if (expect_true( dec->ref_stashes != NULL )) {
            class_entry= (SV *) PTABLE_fetch(dec->ref_stashes, (void *)ofs);
        }
        /* Check if we actually got a class_entry back. If we didn't then we need
         * to deserialize the class name */
        if (!class_entry) {
            from= dec->buf.body_pos + ofs;
            tag= *from++ & ~SRL_HDR_TRACK_FLAG;
            if (IS_SRL_HDR_SHORT_BINARY(tag)) {
                key_len_uv= SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag);
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
                key_len= (U32)key_len_uv;
            }
            else
            if (tag == SRL_HDR_BINARY) {
                key_len_uv = S_read_varint_uv_length_char_ptr(
                    aTHX_ &from, copytag_start,
                    " while reading class name via COPY"
                );
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
                if (expect_false((UV)(U32)key_len_uv != key_len_uv))
                    SRL_RDR_ERROR(dec->pbuf, "Class name is too large for this platform");
                key_len = (U32)key_len_uv;
            }
            else
            if (tag == SRL_HDR_STR_UTF8) {
                key_len_uv = S_read_varint_uv_length_char_ptr(
                    aTHX_ &from, copytag_start,
                    " while reading UTF8 class name via COPY"
                );
                SRL_CHECK_MAX_STRING_LENGTH(dec, key_len_uv, "class name");
                if (expect_false((UV)(U32)key_len_uv != key_len_uv))
                    SRL_RDR_ERROR(dec->pbuf, "Class name is too large for this platform");
                key_len = (U32)key_len_uv;
                flags = flags | SVf_UTF8;
            }
            else {
                SRL_RDR_ERROR_BAD_COPY(dec->pbuf, SRL_HDR_OBJECT);
            }
            if (expect_false(from > copytag_start
                    || (UV)(copytag_start - from) < key_len_uv)) {
                SRL_RDR_ERRORf2(dec->pbuf,
                    COPY_OFFSET_ERROR_FMT_PREFIX " while reading classname", (UV)ofs, key_len_uv);
            }
            if ((flags & SVf_UTF8) && key_len > 0 && !is_utf8_string(from, key_len))
                SRL_RDR_ERROR_PANIC(dec->pbuf, "utf8 flagged classname is not actually utf8");
        }
    } else {
        SRL_RDR_ERROR_UNEXPECTED(dec->pbuf, tag, "a class name");
    }

    /* At this point we may or may not have a class stash. If they used a Copy there
     * is a decent chance we do. */
    SRL_ASSERT_REF_PTR_TABLES(dec);
    /* A COPY of this OBJECT tag re-reads an inline class name at the same
     * offset; reuse its registration so objects queued earlier against it
     * are still blessed. */
    if (!class_entry)
        class_entry= (SV *) PTABLE_fetch(dec->ref_stashes, (void *)storepos);
    if (!class_entry) {
        /* no class stash - so we need to look it up and then store it away
         * for future use. Only a frozen object needs the package now; for
         * the others it is created when they are blessed. */
        class_entry= (SV *) gv_stashpvn((char *)from, key_len,
            obj_tag == SRL_HDR_OBJECT_FREEZE ? flags : flags & ~GV_ADD);
        if (!class_entry)
            class_entry= sv_2mortal(newSVpvn_flags((char *)from, key_len, flags & SVf_UTF8));
        PTABLE_store(dec->ref_stashes, (void *)storepos, (void *)class_entry);
        /* Since this is the first time we have seen this stash then it is the first time
         * that we have stored an item in the ref_bless_av hash as well. So create a new one
         * and store it away. */
        av= newAV();
        sv_2mortal((SV*)av);
        PTABLE_store(dec->ref_bless_av, (void *)storepos, (void *)av);
    } else {
        /* we have a class stash so we should have a ref_bless_av as well. */
        av= (AV *)PTABLE_fetch(dec->ref_bless_av, (void *)storepos);
        if ( !av )
            SRL_RDR_ERRORf1(dec->pbuf, "Panic, no ref_bless_av for %"UVuf, (UV)storepos);
    }

#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    /* at this point we have class name read and have coressponding records in
     * dec->dec->ref_stashes and dec->ref_bless_av. So, we can simply fetch
     * from hashes outside this function. The code */
    if (read_class_name_only) return;
#else
    assert(into != NULL);
    assert(obj_tag != 0);
#endif

    srl_track_class(aTHX_ dec, class_entry);
    SRL_DEC_SET_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE);
    if (expect_false( obj_tag == SRL_HDR_OBJECT_FREEZE )) {
        srl_read_frozen_object(aTHX_ dec, srl_class_stash(aTHX_ dec, storepos, class_entry), into);
    } else {

        /* We now have a stash so we /could/ bless... except that
         * we don't actually want to do so right now. We want to defer blessing
         * until the full packet has been read. Yes it is more overhead, but
         * we really dont want to trigger DESTROY methods from a partial
         * deparse. So we insert the item into an array to be blessed later. */
        av_push(av, SvREFCNT_inc(into));

        /* now deparse the thing we are going to bless */
        srl_read_single_value(aTHX_ dec, into, NULL);
        if (expect_false(!SvROK(into)))
            SRL_RDR_ERROR(dec->pbuf, "OBJECT(V) must be followed by a reference");
        if (expect_false(SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_REFUSE_OBJECTS) &&
                !srl_is_canonical_regexp_object(aTHX_ into, class_entry)))
            SRL_RDR_ERROR_REFUSE_OBJECT(dec->pbuf);
        srl_refuse_blessing_alias(aTHX_ dec, SvRV(into));

#if USE_588_WORKAROUND
        /* See 'define USE_588_WORKAROUND' above for a discussion of what this does. */
        if (!SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NO_BLESS_OBJECTS)) {
            HV *stash = srl_class_stash(aTHX_ dec, storepos, class_entry);
            if (!srl_class_allowed(aTHX_ dec->allow_hash, dec->allow_cb, stash))
                SRL_RDR_ERRORf1(dec->pbuf, "Object class '%s' is not in allow_classes", HvNAME(stash));
            sv_bless(into, stash);
        }
#endif
    }
}


SRL_STATIC_INLINE void
srl_read_frozen_object(pTHX_ srl_decoder_t *dec, HV *class_stash, SV *into)
{

    if (!dec->thaw_av)
        SAFE_NEW_AV(dec->thaw_av);

    /* We do this BEFORE we call srl_read_single_value() so that
       thaw_av contains the items in order of us seeing them in the serialized
       dump. We will pop them off the list later on when we do the actual THAW.
       Note that at the time we do this we haven't "filled out" the 'into' var
       with the actual AV that is used for its frozen form. */

    AV_PUSH(dec->thaw_av, into);

    /* now fill out into with the AV that represents the object */
    srl_read_single_value(aTHX_ dec, into, NULL);

    /* validate that we actually deparsed an AV */
    if (expect_false(!SvROK(into) || SvTYPE(SvRV(into)) != SVt_PVAV))
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. OBJECT(V)_FREEZE must be followed by an array reference");

    if (!dec->ref_thawhash)
        SAFE_PTABLE_NEW(dec->ref_thawhash);

    /* REFP may reuse a frozen object, but a second frozen declaration must
     * not overwrite the class/fixup record for the same argument array. */
    if (expect_false(PTABLE_find(dec->ref_thawhash, (void *)SvRV(into))))
        SRL_RDR_ERROR(dec->pbuf, "Frozen argument array is already assigned to an object");

    /* we need to do this *after* we have called srl_read_single_value() as
       we use the address of the AV that into references as the key to find the
       class stash. */
    PTABLE_store(dec->ref_thawhash, (void *)SvRV(into), (void *)class_stash);
}

/* Invoke a THAW callback on the given class. Pass in the next item in the
 * decoder stream. This is implementing the FREEZE/THAW part of
 * SRL_HDR_OBJECT_FREEZE and SRL_HDR_OBJECTV_FREEZE. */
SRL_STATIC_INLINE SV *
srl_thaw_object(pTHX_ srl_decoder_t *dec, HV *class_stash, SV *into)
{
    GV *method = gv_fetchmethod_autoload(class_stash, "THAW", 0);
    char *classname = HvNAME(class_stash);
    SV *replacement = NULL;
    AV *arg_av;

    if (expect_false( method == NULL ))
        SRL_RDR_ERRORf1(dec->pbuf, "No THAW method defined for class '%s'", classname);

    /* Assert that we got a top level array ref as the spec requires.
     * Not throwing an exception here violates expectations down the line and
     * can lead to segfaults. */
    if (expect_false( !SvROK(into) || SvTYPE(SvRV(into)) != SVt_PVAV ))
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. OBJECT(V)_FREEZE used without "
                  "being followed by an array reference");

    arg_av= (AV*)SvRV(into);
    {
        int count;
        SSize_t arg_av_len = av_len(arg_av);
        dSP;

        /* Leave room for the class and serializer arguments before either
         * adding to the array index or passing a count to EXTEND. */
        if (expect_false(arg_av_len > I32_MAX - 3))
            SRL_RDR_ERROR(dec->pbuf, "Too many THAW arguments for the Perl stack");
        ++arg_av_len;

        ENTER;
        SAVETMPS;
        PUSHMARK(SP);

        EXTEND(SP, 2+arg_av_len);
        /* TODO Consider more caching for some of this */
        PUSHs(sv_2mortal(newSVpvn(classname, strlen(classname))));
        /* FIXME do not recreate the following SV. That's dumb and wasteful! -
         * So long as it doesnt get modified! */
        PUSHs(sv_2mortal(newSVpvs("Sereal")));
        /* Push the args into the stack */
        for (count=0 ; count < arg_av_len; count++) {
            /* An earlier THAW callback may have deleted elements through a
             * shared reference to this argument array. Perl passes holes as
             * undef when expanding an array into a function call. */
            SV **arg = av_fetch(arg_av, count, 0);
            PUSHs(arg ? *arg : &PL_sv_undef);
        }

        PUTBACK;
        count = call_sv((SV *)GvCV(method), G_SCALAR);
        /* TODO explore method lookup caching */
        SPAGAIN;

        if (expect_true( count == 1 )) {
            replacement = POPs;
            SvREFCNT_inc(replacement);
        }
        /* If count is not 1, then it's 0. Then into is already undef. */

        PUTBACK;
        FREETMPS;
        LEAVE;
    }
    return sv_2mortal(replacement ? replacement : newSV(0));
}


static SRL_NOINLINE SRL_UNUSED void
srl_read_reserved(pTHX_ srl_decoder_t *dec, U8 tag, SV* into)
{
    const UV len = srl_read_varint_uv_length(aTHX_ dec->pbuf, " while reading reserved");
    (void)tag; /* unused as of now */

    dec->buf.pos += len; /* discard */
    sv_setsv(into, &PL_sv_undef);
}


static SRL_NOINLINE void
srl_read_regexp(pTHX_ srl_decoder_t *dec, SV* into)
{
    SV *sv_pat= sv_2mortal(FRESH_SV());
    U8 pat_tag;
    /* The pattern must be a string. Given a reference to an existing
     * regexp, CALLREGCOMP returns that regexp itself. A COPY may only
     * point at a string, which is checked after reading it. */
    SRL_RDR_ASSERT_SPACE(dec->pbuf, 1, " while reading regexp pattern tag");
    pat_tag= *dec->buf.pos & ~SRL_HDR_TRACK_FLAG;
    if (expect_false( !IS_SRL_HDR_SHORT_BINARY(pat_tag) && pat_tag != SRL_HDR_BINARY
                      && pat_tag != SRL_HDR_STR_UTF8 && pat_tag != SRL_HDR_COPY ))
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. REGEXP pattern must be a string");
    srl_read_single_value(aTHX_ dec, sv_pat, NULL);
    if (expect_false( SvROK(sv_pat) || SvTYPE(sv_pat) > SVt_PVMG || !SvPOK(sv_pat) ))
        SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. REGEXP pattern must be a string");
    SRL_RDR_ASSERT_SPACE(dec->pbuf, 1, " while reading regexp modifer tag");
    /* For now we will serialize the flags as ascii strings. Maybe we should use
     * something else but this is easy to debug and understand - since the modifiers
     * are tagged it doesn't matter much, we can add other tags later */
    if ( expect_true( IS_SRL_HDR_SHORT_BINARY(*dec->buf.pos) ) ) {
        U8 mod_len= SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(*dec->buf.pos++);
        U32 flags= 0;
        U8 seen_x = 0;
        U8 a_count = 0;
        U8 charset = 0;
        SRL_RDR_ASSERT_SPACE(dec->pbuf, mod_len, " while reading regexp modifiers");
        while (mod_len > 0) {
            mod_len--;
            switch (*dec->buf.pos++) {
                case 'm':
                    flags= flags | PMf_MULTILINE;
                    break;
                case 's':
                    flags= flags | PMf_SINGLELINE;
                    break;
                case 'i':
                    flags= flags | PMf_FOLD;
                    break;
                case 'x':
                    if (seen_x) {
                        /* The bit was reserved in 5.21, but /xx was only
                         * implemented in 5.25.9 (stable 5.26). */
#if PERL_VERSION > 25 || (PERL_VERSION == 25 && PERL_SUBVERSION >= 9)
                        flags |= PMf_EXTENDED_MORE;
#else
                        SRL_RDR_ERROR(dec->pbuf, "Regexp modifier '/xx' requires Perl 5.26 or later");
#endif
                    }
                    seen_x = 1;
                    flags= flags | PMf_EXTENDED;
                    break;
                case 'n':
#ifdef PMf_NOCAPTURE
                    flags |= PMf_NOCAPTURE;
#else
                    SRL_RDR_ERROR(dec->pbuf, "Regexp modifier '/n' requires Perl 5.22 or later");
#endif
                    break;
                case 'p':
#ifdef REGEXP_HAS_P_MODIFIER
                    flags = flags | PMf_KEEPCOPY;
#else
                    SRL_RDR_ERROR(dec->pbuf, "Regexp modifier '/p' requires Perl 5.10 or later");
#endif
                    break;
                case 'd':
                case 'l':
                case 'u':
                case 'a': {
                    U8 modifier = dec->buf.pos[-1];
                    if (charset && charset != modifier)
                        SRL_RDR_ERROR(dec->pbuf, "Conflicting regexp character set modifiers");
                    if (charset == modifier && modifier != 'a')
                        SRL_RDR_ERRORf1(dec->pbuf, "Repeated regexp character set modifier '/%c'", modifier);
                    charset = modifier;
                    if (modifier == 'a' && ++a_count > 2)
                        SRL_RDR_ERROR(dec->pbuf, "Invalid regexp modifier '/aaa'");
#if PERL_VERSION >= 14 || (PERL_VERSION == 13 && PERL_SUBVERSION >= 10)
                    switch (modifier) {
                        case 'd': set_regex_charset(&flags, REGEX_DEPENDS_CHARSET); break;
                        case 'l': set_regex_charset(&flags, REGEX_LOCALE_CHARSET); break;
                        case 'u': set_regex_charset(&flags, REGEX_UNICODE_CHARSET); break;
                        case 'a':
                            set_regex_charset(&flags, a_count == 2
                                ? REGEX_ASCII_MORE_RESTRICTED_CHARSET
                                : REGEX_ASCII_RESTRICTED_CHARSET);
                            break;
                    }
#else
                    SRL_RDR_ERRORf1(dec->pbuf, "Regexp modifier '/%c' requires Perl 5.14 or later", modifier);
#endif
                    break;
                }
                default:
                    SRL_RDR_ERRORf1(dec->pbuf, "Unsupported regexp modifier byte 0x%02x", (unsigned int)dec->buf.pos[-1]);
                    break;
            }
        }
#ifdef MODERN_REGEXP
        {
            SV *referent;

            /* compile the regex */
            referent= (SV*)CALLREGCOMP(sv_pat, flags);
            if (!referent)
                SRL_RDR_ERROR(dec->pbuf, "bad regexp pattern");

            /* Store a copy, as qr// and ${qr//} do: perl only hands out
             * copies of a compiled regexp, and relies on that when one is
             * assigned to or freed. sv_setsv() makes the copy. */
            sv_setsv(into, referent);
            SvREFCNT_dec(referent);
        }
#elif defined( TRANSITION_REGEXP )
        {
            REGEXP *referent = CALLREGCOMP(aTHX_ sv_pat, flags);
            sv_magic( into, (SV*)referent, PERL_MAGIC_qr, 0, 0);
            SvFLAGS( into ) |= SVs_SMG;
        }
#else
        {
            PMOP pm; /* grr */
            STRLEN pat_len;
            REGEXP *re;
            char *pat= SvPV(sv_pat, pat_len);

            Zero(&pm,1,PMOP);
            pm.op_pmdynflags= SvUTF8(sv_pat) ? PMdf_CMP_UTF8 : 0;
            pm.op_pmflags= flags;

            re= CALLREGCOMP(aTHX_ pat, pat + pat_len, &pm);
            sv_magic( into, (SV*)re, PERL_MAGIC_qr, 0, 0);
            SvFLAGS( into ) |= SVs_SMG;
        }
#endif
    }
    else {
        SRL_RDR_ERROR(dec->pbuf, "Expecting SRL_HDR_SHORT_BINARY for modifiers of regexp");
    }
}

/* Returns true for UNDEF_DEADLY so the caller can use the ordinary UNDEF
 * path, including use_undef aliasing and the original tag's tracking bit. */
static SRL_NOINLINE int
srl_read_extend(pTHX_ srl_decoder_t *dec, SV* into)
{
    U8 ext_tag;
    if (expect_false(dec->proto_version < 6))
        SRL_RDR_ERROR(dec->pbuf, "EXTEND tag requires protocol version 6 or later");
    SRL_RDR_ASSERT_SPACE(dec->pbuf, 1, " while reading extended tag ID");
    ext_tag = *dec->buf.pos++;
    if (ext_tag == SRL_EXT_DECLARE) {
        if (dec->proto_version < 7)
            SRL_RDR_ERROR(dec->pbuf, "DECLARE tag requires protocol version 7 or later");
        SRL_RDR_ERROR(dec->pbuf, "Declaration outside document prefix");
    }
    if (ext_tag == SRL_EXT_UNDEF_DEADLY) {
        if (dec->undef_deadly_policy == SRL_UNDEF_DEADLY_DIE)
            SRL_RDR_ERROR(dec->pbuf, "Encountered UNDEF_DEADLY extended tag");
        if (dec->undef_deadly_policy == SRL_UNDEF_DEADLY_WARN) {
            warn("Encountered UNDEF_DEADLY extended tag");
            srl_assert_input_unchanged(aTHX_ dec);
        }
        return 1;
    }
    else if (ext_tag == SRL_EXT_VSTRING_BINARY)
        srl_read_vstring(aTHX_ dec, into, 0);
    else if (ext_tag == SRL_EXT_VSTRING_UTF8)
        srl_read_vstring(aTHX_ dec, into, 1);
    else
        SRL_RDR_ERRORf1(dec->pbuf, "Unknown extended tag ID %u", (unsigned int)ext_tag);
    return 0;
}

/* Outside the core, SV_DO_COW_SVSETSV is 0 and sv_setsv() never shares a
 * buffer. SV_COW_SHARED_HASH_KEYS asks for copy-on-write explicitly; perls
 * without it simply copy. */
#ifdef SV_COW_SHARED_HASH_KEYS
#define SRL_SV_COW_FLAGS (SV_COW_SHARED_HASH_KEYS|SV_NOSTEAL)
#else
#define SRL_SV_COW_FLAGS SV_NOSTEAL
#endif

static SRL_NOINLINE void
srl_read_copy(pTHX_ srl_decoder_t *dec, SV* into)
{
    const U8 *copytag_start = dec->buf.pos - 1;
    UV ofs= srl_read_backref_offset(aTHX_ dec, " while reading COPY tag");
    const U8 *target_start = dec->buf.body_pos + ofs;
    const U8 *packet_end = dec->buf.end;
    const UV owed_bytes = dec->owed_bytes;

    if (expect_false( dec->save_pos )) {
        SRL_RDR_ERRORf2(dec->pbuf, "nested COPY at offset %d and %d",
                (int)(dec->save_pos - dec->buf.body_pos), (int)ofs );
    }
    if (expect_false( target_start >= copytag_start )) {
        SRL_RDR_ERRORf1(dec->pbuf, "COPY target %d must precede its own tag", (int)ofs);
    }
    {
        /* COPY may only repeat a string. Encoders use it for repeated keys,
         * class names and string values; a COPY of anything else was never
         * legal, and repeating a large container a few bytes at a time lets
         * a small document build an enormous structure. */
        const U8 target_tag = *target_start & ~SRL_HDR_TRACK_FLAG;
        if (expect_false( target_tag != SRL_HDR_BINARY
                       && target_tag != SRL_HDR_STR_UTF8
                       && ( target_tag < SRL_HDR_SHORT_BINARY_LOW
                         || target_tag > SRL_HDR_SHORT_BINARY_HIGH ) ))
        {
            SRL_RDR_ERRORf1(dec->pbuf, "COPY target %d is not a string", (int)ofs);
        }
    }
    if (dec->copy_strings) {
        /* A later COPY of the same string shares the first copy's buffer
         * through copy-on-write where Perl supports it, so a big string
         * repeated by many COPYs is not rebuilt for each of them. */
        SV *shared = (SV *)PTABLE_fetch(dec->copy_strings, (void *)target_start);
        if (shared) {
            sv_setsv_flags(into, shared, SRL_SV_COW_FLAGS);
#if defined(PERL_COPY_ON_WRITE) || defined(PERL_NEW_COPY_ON_WRITE)
            /* A buffer counts its sharers in one byte, so after about 254
             * of them sv_setsv() makes a full copy. Share that new buffer
             * from now on, rather than copying every later COPY in full.
             * Perls 5.20 and 5.22 spell the macro PERL_NEW_COPY_ON_WRITE. */
            if (SvPOK(into) && SvPVX_const(into) != SvPVX_const(shared))
                sv_setsv_flags(shared, into, SRL_SV_COW_FLAGS);
#endif
            return;
        }
    }
    dec->save_pos= dec->buf.pos;
    dec->buf.pos= target_start;
    /* Bound the entire copied value, including lengths and nested values,
     * to bytes preceding COPY. Checking only its start is insufficient. */
    dec->buf.end= copytag_start;
    /* What enclosing containers owe lies after the COPY tag. */
    dec->owed_bytes= 0;
    srl_read_single_value(aTHX_ dec, into, NULL);
    dec->owed_bytes= owed_bytes;
    dec->buf.end= packet_end;
    dec->buf.pos= dec->save_pos;
    dec->save_pos= 0;
    {
        SV *shared;
        if (!dec->copy_strings) {
            dec->copy_strings = PTABLE_new();
            dec->copy_strings_av = newAV();
        }
        shared = newSV(0);
        sv_setsv_flags(shared, into, SRL_SV_COW_FLAGS);
        av_push(dec->copy_strings_av, shared);
        PTABLE_store(dec->copy_strings, (void *)target_start, shared);
    }
}



/****************************************************************************
 * MAIN DISPATCH SUB - ALL ROADS LEAD HERE                                  *
 ****************************************************************************/

void
srl_decode_single_value(pTHX_ srl_decoder_t *dec, SV* into, SV** container)
{
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    srl_reader_char_ptr start = dec->buf.pos;
#endif
    srl_read_single_value(aTHX_ dec, into, container);
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    if (start != dec->buf.body_start && dec->ref_seenhash && dec->ref_seenhash->tbl_items) {
        srl_reader_char_ptr end = dec->buf.pos;
        srl_index_partial_objects(aTHX_ dec);
        if (dec->partial_index->late_objects) {
            ptable_ptr late = dec->partial_index->late_objects;
            ptable_ptr seen = dec->ref_seenhash;
            ptable_ptr smaller = late->tbl_items < seen->tbl_items ? late : seen;
            PTABLE_ENTRY_t *entry;
            PTABLE_ITER_t *it = PTABLE_iter_new_flags(smaller, PTABLE_FLAG_AUTOCLEAN);
            AV *pending = NULL;
            while ((entry = PTABLE_iter_next(it))) {
                UV offset = PTR2UV(PTABLE_fetch(late, entry->key));
                if (offset && PTABLE_fetch(seen, entry->key)) {
                    srl_reader_char_ptr obj = dec->buf.body_pos + offset;
                    if (obj < start || obj >= end) {
                        if (!pending) pending = (AV *)sv_2mortal((SV *)newAV());
                        av_push(pending, newSVuv(offset));
                    }
                }
            }
            PTABLE_iter_free(it);
            /* Replaying a class declaration can add tracked values: finish
             * iterating over the original table before modifying it. */
            if (pending) {
                SSize_t i;
                for (i = 0; i <= av_len(pending); ++i) {
                    SV *wrapper = sv_2mortal(FRESH_SV());
                    dec->buf.pos = dec->buf.body_pos + SvUV(*av_fetch(pending, i, 0));
                    srl_read_single_value(aTHX_ dec, wrapper, NULL);
                }
            }
            dec->buf.pos = end;
        }
    }
#endif
    if (expect_false(SRL_DEC_HAVE_OPTION(dec, SRL_F_DECODER_NEEDS_FINALIZE)))
        srl_finalize_structure(aTHX_ dec);
}

SRL_STATIC_INLINE void
srl_read_single_value(pTHX_ srl_decoder_t *dec, SV* into, SV** container)
{
    srl_read_single_value_ex(aTHX_ dec, into, container, 0);
}

/* is_refn_referent is set only by srl_read_refn(). An ARRAY or HASH tag
 * describes the aggregate itself, which in Perl can only exist behind a
 * reference; anywhere else it would turn the destination scalar into an
 * AV/HV body in place. */
SRL_STATIC_INLINE void
srl_read_single_value_ex(pTHX_ srl_decoder_t *dec, SV* into, SV** container, int is_refn_referent)
{
    STRLEN len;
    U8 tag;
    int is_ref = 0;
    const U8 *track_it = NULL;

    /* Count every recursive value parse here. Counting only reference
     * container tags misses plain ARRAY/HASH, object payloads, WEAKEN, and
     * other tags that recurse through srl_read_single_value(). A crafted
     * packet could otherwise exhaust the C stack without reaching the
     * configured recursion limit. */
    DEPTH_INCREMENT(dec);

  read_again:
    if (expect_false( SRL_RDR_DONE(dec->pbuf) ))
        SRL_RDR_ERROR(dec->pbuf, "unexpected end of input stream while expecting a single value");

    tag= *dec->buf.pos++;

  read_tag:
    switch (tag) {
        CASE_SRL_HDR_POS:
            srl_setiv(aTHX_ dec, into, container, track_it, (IV)tag);
            break;
        CASE_SRL_HDR_NEG:
            srl_setiv(aTHX_ dec, into, container, track_it, (IV)(tag - 32));
            break;
        CASE_SRL_HDR_SHORT_BINARY:
            len= (STRLEN)SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag);
            SRL_CHECK_MAX_STRING_LENGTH(dec, len, "string");
            SRL_RDR_ASSERT_SPACE(dec->pbuf, len, " while reading ascii string");
            sv_setpvn(into,(char*)dec->buf.pos,len);
            dec->buf.pos += len;
            break;
        CASE_SRL_HDR_HASHREF:       srl_read_hash(aTHX_ dec, into, tag);  is_ref = 1; break;
        CASE_SRL_HDR_ARRAYREF:      srl_read_array(aTHX_ dec, into, tag); is_ref = 1; break;
        case SRL_HDR_VARINT:        srl_read_varint_into(aTHX_ dec, into, container, track_it); break;
        case SRL_HDR_ZIGZAG:        srl_read_zigzag_into(aTHX_ dec, into, container, track_it); break;
        case SRL_HDR_NEG_VARINT:
            if (expect_false(dec->proto_version < 6))
                SRL_RDR_ERROR(dec->pbuf, "NEG_VARINT tag requires protocol version 6");
            srl_read_neg_varint_into(aTHX_ dec, into, container, track_it);
            break;

        case SRL_HDR_FLOAT:         srl_read_float(aTHX_ dec, into);                  break;

        case SRL_HDR_FLOAT_128:
            if (expect_false(dec->proto_version < 5))
                SRL_RDR_ERROR(dec->pbuf, "FLOAT_128 tag requires protocol version 5 or later");
            srl_read_float_128(aTHX_ dec, into);
            break;

        case SRL_HDR_DOUBLE:        srl_read_double(aTHX_ dec, into);                 break;

        case SRL_HDR_LONG_DOUBLE:   srl_read_long_double(aTHX_ dec, into);            break;

        case SRL_HDR_NO:
            if (expect_false(dec->proto_version < 5))
                SRL_RDR_ERROR(dec->pbuf, "NO tag requires protocol version 5 or later");
            sv_setsv(into, &PL_sv_no);
            break;
        case SRL_HDR_FALSE:         sv_setsv(into, &PL_sv_no);                        break;

        case SRL_HDR_YES:
            if (expect_false(dec->proto_version < 5))
                SRL_RDR_ERROR(dec->pbuf, "YES tag requires protocol version 5 or later");
            sv_setsv(into, &PL_sv_yes);
            break;
        case SRL_HDR_TRUE:          sv_setsv(into, &PL_sv_yes);                       break;

        case SRL_HDR_CANONICAL_UNDEF:
            if (expect_false(dec->proto_version < 3))
                SRL_RDR_ERROR(dec->pbuf, "CANONICAL_UNDEF tag requires protocol version 3 or later");
            /* fall through */
        case SRL_HDR_UNDEF:
        {
            if (container && SRL_DEC_HAVE_OPTION(dec,SRL_F_DECODER_USE_UNDEF)){
                SvREFCNT_dec(into);
                *container= &PL_sv_undef;
                if ( track_it )
                    srl_track_sv(aTHX_ dec, track_it, *container);
            } else {
                sv_setsv(into, &PL_sv_undef);
            }
        }
        break;

        case SRL_HDR_BINARY:        srl_read_string(aTHX_ dec, 0, into);              break;
        case SRL_HDR_STR_UTF8:      srl_read_string(aTHX_ dec, 1, into);              break;

        case SRL_HDR_WEAKEN:        srl_read_weaken(aTHX_ dec, into);       is_ref=1; break;
        case SRL_HDR_REFN:          srl_read_refn(aTHX_ dec, into);         is_ref=1; break;
        case SRL_HDR_REFP:          srl_read_refp(aTHX_ dec, into);         is_ref=1; break;
        case SRL_HDR_OBJECT_FREEZE:
            if (expect_false(dec->proto_version < 2))
                SRL_RDR_ERROR(dec->pbuf, "FREEZE object tags require protocol version 2 or later");
            srl_read_object(aTHX_ dec, into, tag, 0); is_ref=1; break;
        case SRL_HDR_OBJECT:        srl_read_object(aTHX_ dec, into, tag, 0); is_ref=1; break;
        case SRL_HDR_OBJECTV_FREEZE:
            if (expect_false(dec->proto_version < 2))
                SRL_RDR_ERROR(dec->pbuf, "FREEZE object tags require protocol version 2 or later");
            srl_read_objectv(aTHX_ dec, into, tag); is_ref=1; break;
        case SRL_HDR_OBJECTV:       srl_read_objectv(aTHX_ dec, into, tag); is_ref=1; break;
        case SRL_HDR_COPY:          srl_read_copy(aTHX_ dec, into); is_ref=SvROK(into) ? 1 : 0; break;
        case SRL_HDR_EXTEND:
            if (srl_read_extend(aTHX_ dec, into)) {
                tag = SRL_HDR_UNDEF;
                goto read_tag;
            }
            break;
        case SRL_HDR_HASH:
            if (expect_false(!is_refn_referent))
                SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. HASH tag is only valid as the referent of a REFN");
            srl_read_hash(aTHX_ dec, into, 0);
            break;
        case SRL_HDR_ARRAY:
            if (expect_false(!is_refn_referent))
                SRL_RDR_ERROR(dec->pbuf, "Corrupted packet. ARRAY tag is only valid as the referent of a REFN");
            srl_read_array(aTHX_ dec, into, 0);
            break;
        case SRL_HDR_REGEXP:        srl_read_regexp(aTHX_ dec, into);                 break;
        case SRL_HDR_ALIAS:
        {
            UV offset;
            SV *alias;
            if (!container)
                SRL_RDR_ERROR(dec->pbuf, "ALIAS tag not inside container, corrupt packet?");
            offset= srl_read_backref_offset(aTHX_ dec," while reading ALIAS tag");
            alias= srl_fetch_item(aTHX_ dec, offset, "ALIAS");
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
            if (!alias) alias= srl_follow_refp_alias_reference(aTHX_ dec, offset, 0);
#endif
            /* A tracked ARRAY/HASH tag tracks the aggregate itself, which
             * cannot be stored as an element or value; encoders only
             * emit ALIAS for scalars. */
            if (expect_false( SvTYPE(alias) >= SVt_PVAV ))
                SRL_RDR_ERRORf1(dec->pbuf, "Corrupted packet. ALIAS tag refers to a %s, not a scalar",
                    sv_reftype(alias, 0));
            SvREFCNT_inc(alias);
            SvREFCNT_dec(into);
            *container= alias;
            if (track_it)
                srl_track_sv(aTHX_ dec, track_it, alias);
            DEPTH_DECREMENT(dec);
            return;
        }
        break;
        case SRL_HDR_PAD:           /* no op */
            while (SRL_RDR_NOT_DONE(dec->pbuf) && *dec->buf.pos == SRL_HDR_PAD)
                dec->buf.pos++;
            goto read_again;
        break;
        default:
            if (tag & SRL_HDR_TRACK_FLAG) {
                tag= tag & ~SRL_HDR_TRACK_FLAG;
                if (!track_it)
                    track_it = dec->buf.pos-1;
                srl_track_sv(aTHX_ dec, dec->buf.pos-1, into);
                goto read_tag;
            } else { 
                SRL_RDR_ERROR_UNEXPECTED(dec->pbuf, tag, " single value");
            }
        break;
    }

    /* UNDEF and integer aliasing may have replaced and freed the original
     * destination. Apply readonly flags to the value now in the container. */
    if (container)
        into = *container;

    /* they want us to set all SVs readonly, or only the non-ref */
#define SUPPORT_READONLY 1
#if SUPPORT_READONLY
    if ( expect_false(dec->flags_readonly) )
    {
        if (
             dec->flags_readonly == 1 || !is_ref
        ) {
#if PERL_VERSION < 16
            /* Perl 5.14 mistakes FAKE + READONLY regexp copies for shared
             * hash-key strings during cleanup. A readonly regexp cannot
             * be assigned to, so it does not need FAKE's coercion hook. */
            if (is_ref && SvTYPE(SvRV(into)) == SVt_REGEXP)
                SvFAKE_off(SvRV(into));
            if (SvTYPE(into) == SVt_REGEXP)
                SvFAKE_off(into);
#endif
            if (is_ref && !SvREADONLY(SvRV(into)) ) {
                SvREADONLY_on(SvRV(into));
            }
            if (!SvREADONLY(into)) {
                SvREADONLY_on(into);
            }
        }
    }
#endif


    DEPTH_DECREMENT(dec);
    return;
}
