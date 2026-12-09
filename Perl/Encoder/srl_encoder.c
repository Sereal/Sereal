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
#include <string.h>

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

/* Marks hash keys that are not in the shared string table; the flag was
 * renamed across perl versions. */
#if defined(HVhek_NOTSHARED)
#define SRL_HVhek_NOTSHARED HVhek_NOTSHARED
#elif defined(HVhek_UNSHARED)
#define SRL_HVhek_NOTSHARED HVhek_UNSHARED
#else
#define SRL_HVhek_NOTSHARED 0
#endif

/* hv_backreferences_p is not marked as exported in embed.fnc in any perl */
#if (PERL_VERSION >= 10)
#define HAS_HV_BACKREFS
#endif

#include "srl_protocol.h"
#include "srl_encoder.h"
#include "srl_common.h"
#include "srl_float.h"
#include "ptable.h"
#include "srl_buffer.h"
#include "srl_compress.h"
#include "qsort.h"
#include "srl_siphash.h"
#include "srl_checksum_policy.h"

SRL_STATIC_INLINE void
srl_encode_u64_le(srl_u64 value, U8 out[8])
{
    U8 i;
    for (i = 0; i < 8; i++)
        out[i] = (U8)(value >> (8 * i));
}

SRL_STATIC_INLINE size_t
srl_encode_varint_uv(UV value, U8 *out)
{
    size_t len = 0;
    while (value >= 0x80) {
        out[len++] = (U8)((value & 0x7f) | 0x80);
        value >>= 7;
    }
    out[len++] = (U8)value;
    return len;
}

/* Add the version-6 integrity envelope around the existing raw/compressed
 * payload. The MAC covers the packet header, checksum version, payload length,
 * and payload; only the tag bytes themselves are excluded. */
SRL_STATIC_INLINE void
srl_protect_packet(pTHX_ srl_encoder_t *enc, const size_t sereal_header_len)
{
    U8 checksum_len_bytes[SRL_MAX_VARINT_LENGTH];
    U8 payload_len_bytes[SRL_MAX_VARINT_LENGTH];
    U8 tag_bytes[SRL_CHECKSUM_TAG_LENGTH_128];
    size_t tag_len;
    size_t checksum_len_varint_size;
    size_t payload_len_varint_size;
    size_t packet_len;
    size_t payload_len;
    size_t extra_len;
    U8 *envelope;
    U8 *tag;
    U8 *payload_len_field;
    srl_u64 digest;
    srl_siphash_ctx sip;

    packet_len = (size_t)BUF_POS_OFS(&enc->buf);
    if (expect_false(sereal_header_len > packet_len))
        croak("Internal error: invalid Sereal header length");

    payload_len = packet_len - sereal_header_len;
    if ((size_t)(UV)payload_len != payload_len)
        croak("Sereal packet payload is too large for this platform's UV type");

    tag_len = srl_checksum_tag_length(enc->siphash_version);

    checksum_len_varint_size = srl_encode_varint_uv((UV)tag_len, checksum_len_bytes);
    payload_len_varint_size = srl_encode_varint_uv((UV)payload_len, payload_len_bytes);
    extra_len = 1 + checksum_len_varint_size + tag_len + payload_len_varint_size;
    BUF_SIZE_ASSERT(&enc->buf, extra_len);

    /* BUF_SIZE_ASSERT may relocate the buffer. Recompute packet pointers. */
    envelope = (U8 *)enc->buf.start + sereal_header_len;
    Move(envelope, envelope + extra_len, payload_len, U8);
    envelope[0] = enc->siphash_version;
    Copy(checksum_len_bytes, envelope + 1, checksum_len_varint_size, U8);
    tag = envelope + 1 + checksum_len_varint_size;
    payload_len_field = tag + tag_len;
    Copy(payload_len_bytes, payload_len_field, payload_len_varint_size, U8);
    enc->buf.pos += extra_len;

    /* The high bit of the document-type nibble marks the protected form. */
    enc->buf.start[SRL_MAGIC_STRLEN] |= SRL_PROTOCOL_ENCODING_CHECKSUM;

    srl_siphash_init(&sip, enc->checksum_key, enc->siphash_version);
    srl_siphash_update(&sip, (const U8 *)enc->buf.start, (size_t)(tag - (const U8 *)enc->buf.start));
    srl_siphash_update(&sip, payload_len_field, payload_len_varint_size + payload_len);
    if (tag_len == SRL_CHECKSUM_TAG_LENGTH_128) {
        srl_siphash_final128(&sip, tag_bytes);
        Copy(tag_bytes, tag, SRL_CHECKSUM_TAG_LENGTH_128, U8);
    } else {
        digest = srl_siphash_final64(&sip);
        srl_encode_u64_le(digest, tag);
    }
}

/* The ENABLE_DANGEROUS_HACKS (passed through from ENV via Makefile.PL) enables
 * optimizations that may make the code so cozy with a particular version of the
 * Perl core that the code is no longer portable and/or compatible.
 * It would be great to determine where these hacks are safe and enable them
 * where possible. Gut feeling as for portability is that most things will be
 * ok on Unixes, but fail on the stricter Win32. As for compatibility with old
 * versions of perl, all bets are off.
 */
#ifdef ENABLE_DANGEROUS_HACKS
    /* It's unclear why DO_SHARED_HASH_ENTRY_REFCOUNT_CHECK doesn't
     * help much. It basically means breaking perl's encapsulation to
     * check whether a HE (hash entry) that is shared has a refcount > 1
     * and only bothers inserting key into our ptr table if that's the
     * case. Benchmarks don't show much of a difference and it's a high
     * price to pay to break encapsulation for something that's not
     * measureable.
     */
    /* DO_SHARED_HASH_ENTRY_REFCOUNT_CHECK only works on 5.10 and better */
#   define DO_SHARED_HASH_ENTRY_REFCOUNT_CHECK 1
#else
#   define DO_SHARED_HASH_ENTRY_REFCOUNT_CHECK 0
#endif

#if defined(__CYGWIN__)
/* Cygwin's main thread stack is set by the Perl executable. */
#define DEFAULT_MAX_RECUR_DEPTH 4096
#else
#define DEFAULT_MAX_RECUR_DEPTH 8192
#endif
#define PARANOID_MAX_RECUR_DEPTH 2048

#define DEBUGHACK 0

/* some static function declarations */
SRL_STATIC_INLINE void srl_clear_seen_hashes(pTHX_ srl_encoder_t *enc);
static void srl_dump_sv(pTHX_ srl_encoder_t *enc, SV *src);
SRL_STATIC_INLINE void srl_dump_svpv(pTHX_ srl_encoder_t *enc, SV *src, int allow_alias);
SRL_STATIC_INLINE void srl_dump_svpv_pv(pTHX_ srl_encoder_t *enc, SV *src, const char *str, STRLEN len, int allow_alias);
static SRL_NOINLINE void srl_dump_svpv_dedupe(pTHX_ srl_encoder_t *enc, const char *str, STRLEN len, int is_utf8, int allow_alias);
static SRL_NOINLINE void srl_dump_vstring(pTHX_ srl_encoder_t *enc, SV *src, int allow_alias);
SRL_STATIC_INLINE void srl_dump_pv(pTHX_ srl_encoder_t *enc, const char* src, STRLEN src_len, int is_utf8);
SRL_STATIC_INLINE void srl_fixup_weakrefs(pTHX_ srl_encoder_t *enc);
static SRL_NOINLINE void srl_dump_av(pTHX_ srl_encoder_t *enc, AV *src, U32 refcnt);
static SRL_NOINLINE void srl_dump_hv(pTHX_ srl_encoder_t *enc, HV *src, U32 refcnt);
SRL_STATIC_INLINE void srl_dump_hk(pTHX_ srl_encoder_t *enc, HE *src, const int share_keys);
SRL_STATIC_INLINE void srl_dump_hk_sv(pTHX_ srl_encoder_t *enc, SV *src);
SRL_STATIC_INLINE void srl_dump_nv(pTHX_ srl_encoder_t *enc, SV *src);
SRL_STATIC_INLINE void srl_dump_ivuv(pTHX_ srl_encoder_t *enc, SV *src);
static SRL_NOINLINE int srl_dump_classname(pTHX_ srl_encoder_t *enc, SV *referent, SV *replacement);
static SRL_NOINLINE SV *srl_get_frozen_object(pTHX_ srl_encoder_t *enc, SV *src, SV *referent);
static SRL_NOINLINE void srl_handle_unsupported_svtype(pTHX_ srl_encoder_t *enc, SV *src, svtype svt, SV *refsv, SSize_t ref_rewrite_pos, UV weak_rewrite_ofs);
SRL_STATIC_INLINE int srl_class_allowed(pTHX_ srl_encoder_t *enc, HV *allow_hash,
    SV *allow_cb, HV *stash, SV *src, SV *referent, int with_object);
SRL_STATIC_INLINE PTABLE_t *srl_init_string_hash(srl_encoder_t *enc);
SRL_STATIC_INLINE PTABLE_t *srl_init_ref_hash(srl_encoder_t *enc);
SRL_STATIC_INLINE PTABLE_t *srl_init_freezeobj_svhash(srl_encoder_t *enc);
SRL_STATIC_INLINE PTABLE_t *srl_init_weak_hash(srl_encoder_t *enc);

/* Note: This returns an encoder struct pointer because it will
 *       clone the current encoder struct if it's dirty. That in
 *       turn means in order to access the output buffer, you need
 *       to inspect the returned encoder struct. If necessary, it
 *       will be cleaned up automatically by Perl, so don't bother
 *       freeing it. */
SRL_STATIC_INLINE srl_encoder_t *srl_dump_data_structure(pTHX_ srl_encoder_t *enc, SV *src, SV *user_header_src);

/* Borrow ordinary input while traversing it. Only an actual call into Perl
 * needs strong references and a check that cached iteration storage survived.
 * These frames describe live C state; they do not copy container contents. */
typedef struct srl_encoder_frame {
    struct srl_encoder_frame *parent;
    SV *container;
    HE **cursor;
    size_t sorted_base;
    UV sorted_count;
    /* Captured only when a callback is about to run. */
    void *storage;
    SSize_t limit;
    UV count;
    svtype kind;
    int opaque;
    MAGIC *tie;
    SV *tie_object;
    HE *borrowed_entry;
    SV *borrowed_key;
    SV *active_sorted_key;
    int key_guard;
    int sorted_keyed;
} srl_encoder_frame;

SRL_STATIC_INLINE void
srl_frame_push(srl_encoder_t *enc, srl_encoder_frame *frame, SV *container)
{
    frame->parent = enc->frames;
    frame->container = container;
    enc->frames = frame;
}

/* Callback-heavy encodes add many entries to this table on every run.
 * Recycle at most 4096 entries (about 96 KiB on 64-bit platforms) across
 * runs of a reusable Encoder. The spare entries contain no live SV refs. */
#define SRL_CALLBACK_SPARE_LIMIT 4096

SRL_STATIC_INLINE void
srl_callback_hold(pTHX_ srl_encoder_t *enc, SV *value)
{
    PTABLE_t *table;
    PTABLE_ENTRY_t *entry;
    UV bucket;

    if (!value)
        return;
    table = enc->callback_seen;
    if (PTABLE_find(table, value))
        return;
    if (enc->callback_spare) {
        entry = enc->callback_spare;
        enc->callback_spare = entry->next;
        enc->callback_spare_count--;
    } else {
        Newx(entry, 1, PTABLE_ENTRY_t);
    }
    bucket = PTABLE_HASH(value) & table->tbl_max;
    entry->key = value;
    entry->value = INT2PTR(void *, 1);
    entry->next = table->tbl_ary[bucket];
    table->tbl_ary[bucket] = entry;
    table->tbl_items++;
    if (entry->next && table->tbl_items > table->tbl_max)
        PTABLE_grow(table);
    av_push(enc->callback_keepalive, SvREFCNT_inc(value));
}

SRL_STATIC_INLINE void
srl_callback_clear_seen(srl_encoder_t *enc)
{
    PTABLE_t *table = enc->callback_seen;
    UV i;
    if (!table || !table->tbl_items)
        return;
    for (i = 0; i <= table->tbl_max; i++) {
        PTABLE_ENTRY_t *entry = table->tbl_ary[i];
        while (entry) {
            PTABLE_ENTRY_t *next = entry->next;
            if (enc->callback_spare_count < SRL_CALLBACK_SPARE_LIMIT) {
                entry->next = enc->callback_spare;
                enc->callback_spare = entry;
                enc->callback_spare_count++;
            } else {
                Safefree(entry);
            }
            entry = next;
        }
        table->tbl_ary[i] = NULL;
    }
    table->tbl_items = 0;
}

SRL_STATIC_INLINE void
srl_callback_free_spare(srl_encoder_t *enc)
{
    while (enc->callback_spare) {
        PTABLE_ENTRY_t *entry = enc->callback_spare;
        enc->callback_spare = entry->next;
        Safefree(entry);
    }
    enc->callback_spare_count = 0;
}

/* Both SVs and HEKs are aligned. Tag SV identities so one offset table can
 * distinguish class/object identities from shared hash-key identities. */
#define SRL_CLASS_ID(value) INT2PTR(void *, PTR2UV(value) | (UV)1)

SRL_STATIC_INLINE void
srl_callback_hold_key(pTHX_ srl_encoder_t *enc, HEK *hek)
{
    /* newSVhek upgrades WASUTF8 keys into private copies. Keep the actual
     * shared allocation instead; this scalar is only used for its lifetime. */
    SV *keeper = newSV_type(SVt_PV);
    SvPV_set(keeper, (char *)HEK_KEY(share_hek_hek(hek)));
    SvCUR_set(keeper, HEK_LEN(hek));
    SvLEN_set(keeper, 0);
#ifdef SvIsCOW_on
    SvIsCOW_on(keeper);
#else
    SvREADONLY_on(keeper);
    SvFAKE_on(keeper);
#endif
    SvPOK_on(keeper);
    if (HEK_UTF8(hek))
        SvUTF8_on(keeper);
    av_push(enc->callback_keepalive, keeper);
}

static void
srl_callback_begin(pTHX_ srl_encoder_t *enc, SV *value, SV *reference)
{
    srl_encoder_frame *frame;
    if (!SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS)) {
        if (!enc->callback_keepalive)
            enc->callback_keepalive = newAV();
        if (!enc->callback_seen)
            enc->callback_seen = PTABLE_new_size(3);
        srl_callback_hold(aTHX_ enc, enc->root_src);
        srl_callback_hold(aTHX_ enc, enc->header_src);
        /* Keep previously tracked identities alive before user code can
         * release them and recycle their addresses. */
        if (enc->ref_seenhash) {
            PTABLE_ITER_t *it = PTABLE_iter_new(enc->ref_seenhash);
            PTABLE_ENTRY_t *entry;
            while ((entry = PTABLE_iter_next(it)))
                srl_callback_hold(aTHX_ enc, (SV *)entry->key);
            PTABLE_iter_free(it);
        }
        if (enc->str_seenhash) {
            PTABLE_ITER_t *it = PTABLE_iter_new(enc->str_seenhash);
            PTABLE_ENTRY_t *entry;
            while ((entry = PTABLE_iter_next(it))) {
                if (PTR2UV(entry->key) & (UV)1)
                    srl_callback_hold(aTHX_ enc, INT2PTR(SV *, PTR2UV(entry->key) & ~(UV)1));
                else
                    srl_callback_hold_key(aTHX_ enc, (HEK *)entry->key);
            }
            PTABLE_iter_free(it);
        }
        SRL_ENC_SET_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS);
    }
    srl_callback_hold(aTHX_ enc, value);
    srl_callback_hold(aTHX_ enc, reference);
    for (frame = enc->frames; frame; frame = frame->parent) {
        SV *container = frame->container;
        srl_callback_hold(aTHX_ enc, container);
        frame->kind = SvTYPE(container);
        frame->tie = SvRMAGICAL(container) ? mg_find(container, PERL_MAGIC_tied) : NULL;
        frame->opaque = frame->tie != NULL;
        if (frame->opaque) {
            frame->tie_object = frame->tie->mg_obj;
            srl_callback_hold(aTHX_ enc, frame->tie_object);
            continue;
        }
        if (frame->kind == SVt_PVAV) {
            frame->storage = AvARRAY((AV *)container);
            frame->limit = AvFILLp((AV *)container);
        } else {
            HV *hash = (HV *)container;
            UV i;
#if PERL_VERSION < 36 && !defined(XPERL_VERSION)
            /* Older Perls can move the buckets the first time a hash is
             * iterated. Initialize unused iterator state before recording
             * the storage address so keys() in a callback can leave it alone. */
            if (frame->sorted_count && !SvOOK((SV *)hash))
                (void)hv_iterinit(hash);
#endif
            frame->storage = HvARRAY(hash);
            frame->limit = HvMAX(hash);
            frame->count = HvUSEDKEYS(hash);
            frame->key_guard = 0;
            if (!SvMAGICAL(hash) && frame->cursor && *frame->cursor
                && HeKLEN(*frame->cursor) >= 0) {
                /* Keep just this borrowed key so an O(1) lookup can prove
                 * that the current HE is still live after the callback. */
                frame->borrowed_entry = *frame->cursor;
                frame->borrowed_key = frame->active_sorted_key
                    ? frame->active_sorted_key
                    : sv_2mortal(newSVhek(HeKEY_hek(frame->borrowed_entry)));
                frame->key_guard = 1;
            }
            if (frame->sorted_count && !frame->sorted_keyed) {
                /* The sort already needs this key list. Before the first
                 * callback, give remaining borrowed HEs stable lookup keys.
                 * Validate each HE immediately before use instead of scanning
                 * the entire hash after every callback. Values are still
                 * fetched at use. */
                HE_SV * const sorted = enc->sort_buf + frame->sorted_base;
                for (i = 0; i < frame->sorted_count; i++) {
                    HE_SV *item = &sorted[i];
                    if (item->key.sv) {
                        srl_callback_hold(aTHX_ enc, item->key.sv);
                    } else {
                        item->key.sv = newSVhek(HeKEY_hek(item->val.he));
                        av_push(enc->callback_keepalive, item->key.sv);
                    }
                }
                frame->sorted_keyed = 1;
            }
        }
    }
}

static void
srl_callback_end(pTHX_ srl_encoder_t *enc)
{
    srl_encoder_frame *frame;
    for (frame = enc->frames; frame; frame = frame->parent) {
        SV *container = frame->container;
        if (!container)
            continue;
        if (frame->opaque) {
            MAGIC *tie = SvRMAGICAL(container) ? mg_find(container, PERL_MAGIC_tied) : NULL;
            if (tie != frame->tie || tie->mg_obj != frame->tie_object)
                croak("Sereal: input tied container was modified during encoding");
            continue;
        }
        if (SvTYPE(container) != frame->kind)
            croak("Sereal: input container was modified during encoding");
        if (frame->kind == SVt_PVAV) {
            if (AvARRAY((AV *)container) != frame->storage || AvFILLp((AV *)container) != frame->limit)
                croak("Sereal: input array was modified during encoding");
        } else {
            HV *hash = (HV *)container;
            HE **buckets = HvARRAY(hash);
            UV i;
            HE *current = frame->cursor ? *frame->cursor : NULL;
            int found = current == NULL;
            if (buckets != frame->storage || HvMAX(hash) != (UV)frame->limit
                || HvUSEDKEYS(hash) != frame->count)
                croak("Sereal: input hash was modified during encoding");
            if (frame->key_guard) {
                if (SvMAGICAL(hash)
                    || hv_fetch_ent(hash, frame->borrowed_key, 0, 0) != frame->borrowed_entry)
                    croak("Sereal: input hash was modified during encoding");
                continue;
            }
            if (buckets && current) {
#ifdef XPERL_VERSION
                const UV limit = HvENTRY_LIMIT(hash);
                for (i = 0; i < limit; i++) {
                    HE *entry;
                    for (entry = HvENTRY_FIRST(hash, i); entry;
                         entry = HvENTRY_NEXT(hash, entry)) {
                        if (entry == current)
                            found = 1;
                    }
                }
#else
                for (i = 0; i <= HvMAX(hash); i++) {
                    HE *entry;
                    for (entry = buckets[i]; entry; entry = HeNEXT(entry)) {
                        if (entry == current)
                            found = 1;
                    }
                }
#endif
            }
            if (!found)
                croak("Sereal: input hash was modified during encoding");
        }
    }
}

SRL_STATIC_INLINE void
srl_getmagic(pTHX_ srl_encoder_t *enc, SV *value, SV *reference)
{
    if (SvGMAGICAL(value)) {
        srl_callback_begin(aTHX_ enc, value, reference);
        SvGETMAGIC(value);
        srl_callback_end(aTHX_ enc);
    }
}

#define SRL_GET_STR_PTR_SEENHASH(enc) ( (enc)->str_seenhash == NULL     \
                                    ? srl_init_string_hash(enc)         \
                                   : (enc)->str_seenhash )

#define SRL_GET_REF_SEENHASH(enc) ( (enc)->ref_seenhash == NULL     \
                                    ? srl_init_ref_hash(enc)        \
                                   : (enc)->ref_seenhash )

#define SRL_GET_WEAK_SEENHASH(enc) ( (enc)->weak_seenhash == NULL   \
                                    ? srl_init_weak_hash(enc)       \
                                   : (enc)->weak_seenhash )

#define SRL_GET_WEAK_SEENHASH_OR_NULL(enc) ((enc)->weak_seenhash)

#define SRL_GET_FREEZEOBJ_SVHASH(enc) ( (enc)->freezeobj_svhash == NULL     \
                                        ? srl_init_freezeobj_svhash(enc)    \
                                        : (enc)->freezeobj_svhash )

#define SRL_ENC_UPDATE_BODY_POS(enc) SRL_UPDATE_BODY_POS(&(enc)->buf, (enc)->protocol_version)

#ifndef MAX_CHARSET_NAME_LENGTH
#    define MAX_CHARSET_NAME_LENGTH 2
#endif

#if PERL_VERSION == 10
/*
	Apparently regexes in 5.10 are "modern" but with 5.8 internals
*/
#ifndef RXf_PMf_STD_PMMOD_SHIFT
#    define RXf_PMf_STD_PMMOD_SHIFT 12
#endif
#ifndef RE_EXTFLAGS
#    define RX_EXTFLAGS(re)	((re)->extflags)
#endif
#ifndef RX_PRECOMP
#    define RX_PRECOMP(re) ((re)->precomp)
#endif
#ifndef RX_PRELEN
#    define RX_PRELEN(re) ((re)->prelen)
#endif

/* Maybe this is only on OS X, where SvUTF8(sv) exists but looks at flags that don't exist */
#ifndef RX_UTF8
#    define RX_UTF8(re) (RX_EXTFLAGS(re) & RXf_UTF8)
#endif

#elif defined(SvRX)
#    define MODERN_REGEXP
#    if ( PERL_VERSION > 27 || (PERL_VERSION == 27 && PERL_SUBVERSION >= 3) )
     /* Commit df6b4bd56551f2d39f7c0019c23f27181d8c39c4
      * changed the behavior mentioned below, so that the POK flag is on again. Sigh.
      * So this branch is a deliberate NO-OP, it just makes the conditions easier to read.*/
#    elif ( PERL_VERSION > 17 || (PERL_VERSION == 17 && PERL_SUBVERSION >= 6) )
     /* With commit 8d919b0a35f2b57a6bed2f8355b25b19ac5ad0c5 (perl.git) and
      * release 5.17.6, regular expression are no longer SvPOK (IOW are no longer
      * considered to be containing a string).
      * This breaks some of the REGEXP detection logic in srl_dump_sv, so
      * we need yet another CPP define. */
#        define REGEXP_NO_LONGER_POK
#    endif
#else
#    define INT_PAT_MODS "msix"
#    define RXf_PMf_STD_PMMOD_SHIFT 12
#    define RX_PRECOMP(re) ((re)->precomp)
#    define RX_PRELEN(re) ((re)->prelen)
#    define RX_UTF8(re) ((re)->reganch & ROPT_UTF8)
#    define RX_EXTFLAGS(re) ((re)->reganch)
#    define RXf_PMf_COMPILETIME  PMf_COMPILETIME
#endif

#if defined(MODERN_REGEXP) && !defined(REGEXP_NO_LONGER_POK)
#define DO_POK_REGEXP(enc, src, svt)                                    \
        /* Only need to enter here if we have rather modern regexps,*/  \
        /* but they're still POK (pre 5.17.6). */                       \
        if (expect_false( svt == SVt_REGEXP ) ) {                       \
            srl_dump_regexp(aTHX_ enc, src);                            \
        }                                                               \
        else
#else
#define DO_POK_REGEXP(enc, src, svt) /*no-op*/
#endif



#ifdef SvIsBOOL
#define _SRL_CHECK_BOOL(enc, src, svt)                          \
        if (enc->protocol_version >=5 && SvIsBOOL(src)) {       \
            if (PV == PL_No) {                                  \
                srl_buf_cat_char(&enc->buf, SRL_HDR_NO);        \
            } else {                                            \
                assert(PV == PL_Yes);                           \
                srl_buf_cat_char(&enc->buf, SRL_HDR_YES);       \
            }                                                   \
        }                                                       \
        else
#else
#define _SRL_CHECK_BOOL(enc, src, svt)
#endif

#define _SRL_IF_SIMPLE_DIRECT_DUMP_SV(enc, src, svt, allow_alias)                        \
    if (SvPOK(src)) {                                                       \
        if (expect_false( SvIOK(src) || SvNOK(src) )) {                     \
            STRLEN L;                                                       \
            char *PV= SvPV_nomg(src, L);                                    \
            if ( SvIOK(src) ) {                                             \
                _SRL_CHECK_BOOL(enc, src, svt)                              \
                if ( SvIV_nomg(src) == 0 ) {                                \
                    if ( L == 1 && PV[0] == '0' ) {                         \
                        /* its a true 0 */                                  \
                        srl_buf_cat_char(&enc->buf, SRL_HDR_POS + 0);       \
                    }                                                       \
                    else {                                                  \
                        /* must be a string */                              \
                        srl_dump_svpv_pv(aTHX_ enc, src, PV, L, allow_alias); \
                    }                                                       \
                }                                                           \
                else                                                        \
                if (                                                        \
                    !L ||                                                   \
                    !isDIGIT(PV[L-1]) ||                                    \
                    (                                                       \
                     SvIV_nomg(src) > 0                                     \
                     ? ( PV[0] == '0' || !isDIGIT(PV[0]) )                  \
                     : ( L < 2 || PV[0] != '-' || PV[1] == '0' || !isDIGIT(PV[1]) ) \
                    )                                                       \
                ) {                                                         \
                    srl_dump_svpv_pv(aTHX_ enc, src, PV, L, allow_alias);   \
                }                                                           \
                else {                                                      \
                    if ( SvNOK(src) ) {                                     \
                        /* fallback to checking if the canonical stringified*/ \
                        /* int is the same as the buffer */                 \
                        sv_setiv(enc->scratch_sv,SvIV_nomg(src));           \
                        if ( sv_cmp_flags(enc->scratch_sv,src,0) ) {        \
                            srl_dump_svpv_pv(aTHX_ enc, src, PV, L, allow_alias); \
                        } else {                                            \
                            srl_dump_ivuv(aTHX_ enc, src);                  \
                        }                                                   \
                    } else {                                                \
                        srl_dump_ivuv(aTHX_ enc, src);                      \
                    }                                                       \
                }                                                           \
            }                                                               \
            else {                                                          \
                if ( L <= 8 ||                                              \
                    !isDIGIT(PV[0]) ||                                      \
                    !isDIGIT(PV[L-1]) ||                                    \
                    PV[L-1] == '0' ||                                       \
                     (                                                      \
                      SvNV_nomg(src) > 0.0                                  \
                      ? ( PV[0] == '.' || (PV[0] == '0' && PV[1] != '.') )  \
                      : ( PV[0] != '-' || PV[1] == '.' || (PV[1] == '0' && PV[2] != '.')) \
                     )                                                      \
                ) {                                                         \
                    srl_dump_svpv_pv(aTHX_ enc, src, PV, L, allow_alias);   \
                }                                                           \
                else {                                                      \
                    srl_dump_nv(aTHX_ enc, src);                            \
                }                                                           \
            }                                                               \
        }                                                                   \
        else {                                                              \
            DO_POK_REGEXP(enc,src,svt)                                      \
            srl_dump_svpv_pv(aTHX_ enc, src, SvPVX_const(src), SvCUR(src), allow_alias); \
        }                                                                   \
    }                                                                       \
    else                                                                    \
    if ( SvIOK(src) ) {                                                     \
        srl_dump_ivuv(aTHX_ enc, src);                                  \
    }                                                                   \
    else                                                                \
    /* if its a float then its a float */                               \
    if (SvNOK(src)) {                                                   \
        srl_dump_nv(aTHX_ enc, src);                                    \
    }                                                                   \
    else                                                                \
    /* The POKp, IOKp, NOKp checks below deal with PVLV */              \
    /* if its POK or POKp, then we treat it as a string */              \
    if (SvPOKp(src)) {                                                  \
        DO_POK_REGEXP(enc,src,svt)                                      \
        srl_dump_svpv(aTHX_ enc, src, allow_alias);                                  \
    }                                                                   \
    else                                                                \
    /* if its IOKp then we treat it as an int */                        \
    if (SvIOKp(src)) {                                                  \
        srl_dump_ivuv(aTHX_ enc, src);                                  \
    }                                                                   \
    else                                                                \
    /* if its NOKp then we treat it as an nv */                         \
    if (SvNOKp(src)) {                                                  \
        srl_dump_nv(aTHX_ enc, src);                                    \
    }                                                                   \

#define CALL_SRL_DUMP_SV(enc, src) STMT_START {                                  \
    if (!(src)) {                                                                   \
        srl_buf_cat_char(&(enc)->buf,                                              \
            (enc)->protocol_version >= 3 ? SRL_HDR_CANONICAL_UNDEF : SRL_HDR_UNDEF);\
    }                                                                               \
    else                                                                            \
    {                                                                               \
	svtype svt;								    \
	svt= SvTYPE((src));							    \
        if (svt < SVt_PVMG &&                                                         \
            SvREFCNT((src)) == 1 &&                                                 \
            !SvROK((src))                                                           \
        ) {                                                                         \
            _SRL_IF_SIMPLE_DIRECT_DUMP_SV(enc, src, svt, 1)                         \
            else if (!SvOK((src))) {                                                \
                /* SvREFCNT == 1 rules out immortal &PL_sv_undef (canonical undef). */\
                srl_buf_cat_char(&(enc)->buf, SRL_HDR_UNDEF);                       \
            }                                                                       \
            else {                                                                  \
                srl_dump_sv(aTHX_ (enc), (src));                                    \
            }                                                                       \
        } else {                                                                    \
            srl_dump_sv(aTHX_ (enc), (src));                                        \
        }                                                                           \
    }                                                                               \
} STMT_END

#define CALL_SRL_DUMP_SVP(enc, srcp) STMT_START {                                   \
    if (!(srcp)) {                                                                  \
        srl_buf_cat_char(&(enc)->buf,                                              \
            (enc)->protocol_version >= 3 ? SRL_HDR_CANONICAL_UNDEF : SRL_HDR_UNDEF);\
    } else {                                                                        \
        SV *src= *srcp;                                                             \
        CALL_SRL_DUMP_SV(enc,src);                                                  \
    }                                                                               \
} STMT_END

/* This is fired when we exit the Perl pseudo-block.
 * It frees our encoder and all. Put encoder-level cleanup
 * logic here so that we can simply use croak/longjmp for
 * exception handling. Makes life vastly easier!
 */
void
srl_destructor_hook(pTHX_ void *p)
{
    srl_encoder_t *enc = (srl_encoder_t *)p;
    /* Do not auto-destroy encoder if set to be re-used */
    if (!SRL_ENC_HAVE_OPTION(enc, SRL_F_REUSE_ENCODER)) {
        /* Exception cleanup. Under normal operation, we should have
         * assigned NULL to buf_start after we're done. */
        srl_destroy_encoder(aTHX_ enc);
    }
    else {
        srl_clear_encoder(aTHX_ enc);
    }
}

SRL_STATIC_INLINE void
srl_clear_seen_hashes(pTHX_ srl_encoder_t *enc)
{
    if (enc->ref_seenhash != NULL)
        PTABLE_clear(enc->ref_seenhash);
    if (enc->freezeobj_svhash != NULL)
        PTABLE_clear_dec(aTHX_ enc->freezeobj_svhash);
    if (enc->str_seenhash != NULL)
        PTABLE_clear(enc->str_seenhash);
    if (enc->weak_seenhash != NULL)
        PTABLE_clear(enc->weak_seenhash);
    srl_str_dedupe_clear(aTHX_ &enc->str_dedupe_tbl);
}

SRL_STATIC_INLINE void
srl_reset_or_trim_buffer(pTHX_ srl_buffer_t *buf)
{
    if (buf->start == NULL)
        return;
    if ((size_t)BUF_SIZE(buf) > (size_t)SRL_ENC_BUF_REUSE_MAX_SIZE) {
        srl_buf_free_buffer(aTHX_ buf);
        buf->start = buf->pos = buf->end = buf->body_pos = NULL;
    } else {
        buf->pos = buf->start;
        SRL_SET_BODY_POS(buf, buf->start);
    }
}

void
srl_clear_encoder(pTHX_ srl_encoder_t *enc)
{
    /* TODO I think this could just be made an assert. */
    if (!SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_DIRTY)) {
        warn("Sereal Encoder being cleared but in virgin state. That is unexpected.");
    }

    enc->recursion_depth = 0;
    enc->frames = NULL;
    enc->sort_buf_used = 0;
    if (enc->sort_buf != NULL && enc->sort_buf_cap > SRL_ENC_SORT_BUF_REUSE_MAX_CAP) {
        Safefree(enc->sort_buf);
        enc->sort_buf = NULL;
        enc->sort_buf_cap = 0;
    }
    enc->root_src = enc->header_src = NULL;
    if (enc->callback_seen)
        srl_callback_clear_seen(enc);
    srl_clear_seen_hashes(aTHX_ enc);
    if (enc->callback_keepalive)
        av_clear(enc->callback_keepalive);

    srl_reset_or_trim_buffer(aTHX_ &enc->buf);
    srl_reset_or_trim_buffer(aTHX_ &enc->tmp_buf);

    SRL_ENC_RESET_OPER_FLAG(enc, SRL_OF_ENCODER_DIRTY | SRL_OF_ENCODER_HAS_CALLBACKS);
}

void
srl_destroy_encoder(pTHX_ srl_encoder_t *enc)
{
    enc->frames = NULL;
    if (enc->sort_buf != NULL) {
        Safefree(enc->sort_buf);
        enc->sort_buf = NULL;
        enc->sort_buf_cap = 0;
        enc->sort_buf_used = 0;
    }
    SvREFCNT_dec(enc->callback_keepalive);
    if (enc->callback_seen)
        PTABLE_free(enc->callback_seen);
    srl_callback_free_spare(enc);
    if (enc->buf.start != NULL)
        srl_buf_free_buffer(aTHX_ &enc->buf);

    /* Free tmp buffer only if it was allocated at all. */
    if (enc->tmp_buf.start != NULL)
        srl_buf_free_buffer(aTHX_ &enc->tmp_buf);

    srl_destroy_snappy_workmem(aTHX_ enc->snappy_workmem);
    if (enc->zstd_cctx != NULL) {
        ZSTD_freeCCtx((ZSTD_CCtx *)enc->zstd_cctx);
        enc->zstd_cctx = NULL;
    }

    if (enc->ref_seenhash != NULL)
        PTABLE_free(enc->ref_seenhash);
    if (enc->freezeobj_svhash != NULL) {
        /* The table owns the FREEZE replacement values. A reusable
         * encoder releases them when it is cleared after each encode;
         * a one-shot encoder comes straight here. */
        PTABLE_clear_dec(aTHX_ enc->freezeobj_svhash);
        PTABLE_free(enc->freezeobj_svhash);
    }
    if (enc->str_seenhash != NULL)
        PTABLE_free(enc->str_seenhash);
    if (enc->weak_seenhash != NULL)
        PTABLE_free(enc->weak_seenhash);
    srl_str_dedupe_free(aTHX_ &enc->str_dedupe_tbl);
    if (enc->freeze_allow_hash != NULL)
        SvREFCNT_dec((SV*)enc->freeze_allow_hash);
    if (enc->freeze_allow_cb != NULL)
        SvREFCNT_dec(enc->freeze_allow_cb);
    if (enc->allow_hash != NULL)
        SvREFCNT_dec((SV*)enc->allow_hash);
    if (enc->allow_cb != NULL)
        SvREFCNT_dec(enc->allow_cb);
    if (enc->track_classes != NULL)
        SvREFCNT_dec((SV*)enc->track_classes);

    SvREFCNT_dec(enc->sereal_string_sv);
    SvREFCNT_dec(enc->scratch_sv);

    Safefree(enc);
}

/* allocate an empty encoder struct - flags still to be set up */
SRL_STATIC_INLINE srl_encoder_t *
srl_empty_encoder_struct(pTHX)
{
    srl_encoder_t *enc;
    Newxz(enc, 1, srl_encoder_t);
    if (enc == NULL)
        croak("Out of memory");

    /* Init buffer struct */
    if (expect_false( srl_buf_init_buffer(aTHX_ &(enc->buf), INITIALIZATION_SIZE) != 0 )) {
        Safefree(enc);
        croak("Out of memory");
    }

    enc->protocol_version = SRL_PROTOCOL_VERSION;
    enc->max_recursion_depth = DEFAULT_MAX_RECUR_DEPTH;
    enc->default_recursion_depth = DEFAULT_MAX_RECUR_DEPTH;
    enc->recursion_stack[0] = enc->recursion_stack[1] = NULL;
    enc->zstd_cctx = NULL;

    return enc;
}

/* Construction has no encoded state to clear. Keep a completed encoder
 * through scope exit, but release all partial state if an option croaks. */
static void
srl_encoder_constructor_cleanup(pTHX_ void *p)
{
    srl_encoder_t *enc = (srl_encoder_t *)p;
    if (!SRL_ENC_HAVE_OPTION(enc, SRL_F_REUSE_ENCODER))
        srl_destroy_encoder(aTHX_ enc);
}

static U32
srl_encoder_option_id(pTHX_ sv_with_hash *options, U32 option_count,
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

static void
srl_set_class_allow_list(pTHX_ SV *val, const char *name, HV **allow_hash, SV **allow_cb)
{
    SV *rv = SvROK(val) ? SvRV(val) : NULL;
    if (rv && SvTYPE(rv) == SVt_PVAV) {
        AV *av = (AV*)rv;
        SSize_t i, len = av_len(av) + 1;
        *allow_hash = newHV();
        for (i = 0; i < len; i++) {
            SV **elem = av_fetch(av, i, 0);
            if (elem && SvOK(*elem)) {
                STRLEN klen;
                char *kstr = SvPV(*elem, klen);
                (void)hv_store(*allow_hash, kstr, SvUTF8(*elem) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
            }
        }
    }
    else if (rv && SvTYPE(rv) == SVt_PVHV) {
        HV *src = (HV*)rv;
        HE *ent;
        *allow_hash = newHV();
        hv_iterinit(src);
        while ((ent = hv_iternext(src))) {
            if (SvTRUE(HeVAL(ent))) {
                STRLEN klen;
                char *kstr = HePV(ent, klen);
                (void)hv_store(*allow_hash, kstr, HeUTF8(ent) ? -(I32)klen : (I32)klen, &PL_sv_yes, 0);
            }
        }
    }
    else if (rv && SvTYPE(rv) == SVt_PVCV) {
        *allow_cb = newRV_inc(rv);
    }
    else {
        croak("The '%s' option must be an array ref, hash ref or code ref", name);
    }
}

/* Builds the C-level configuration and state struct. */
srl_encoder_t *
srl_build_encoder_struct(pTHX_ HV *opt, sv_with_hash *options,
                         const U8 *known_option_heads, const U8 *known_option_next)
{
    srl_encoder_t *enc;
    HE *entry;
    SV *val;
    SV *freeze_allow_classes_value = NULL;
    SV *allow_classes_value = NULL;
    SV *track_classes_value = NULL;
    SV *checksum_key = NULL;
    SV *checksum_policy_value = NULL;
    SV *unknown_option_policy_value = NULL;
    AV *unknown_option_keys = NULL;
    SV *canonical_value = NULL;
    SV *sort_keys_value = NULL;
    SV *canonical_refs_value = NULL;
    SV *compress_level_value = NULL;
    SV *compress_threshold_value = NULL;
    SV *snappy_threshold_value = NULL;
    int checksum_mode = SRL_CHECKSUM_MODE_UNSET;
    int protocol_version_set = 0;
    int use_protocol_v1 = 0;
    int compression_set = 0;
    IV compression_format = 0;
    int snappy = 0;
    int snappy_incr = 0;
    int want_freeze = 0;
    int paranoid = 0;
    int refuse_objects_set = 0;
    int max_recursion_depth_set = 0;
    int use_standard_double_set = 0;
    int native_float_requested = 0;

    ENTER;
    enc = srl_empty_encoder_struct(aTHX);
    SAVEDESTRUCTOR_X(&srl_encoder_constructor_cleanup, (void *)enc);
    enc->scratch_sv = newSViv(0);
    SRL_ENC_SET_OPTION(enc, SRL_F_SHARED_HASHKEYS);

    /* Visit supplied options once. Independent settings are applied here;
     * aliases and settings that depend on one another are resolved below. */
    if (opt != NULL) {
        hv_iterinit(opt);
        while ((entry = hv_iternext(opt))) {
            SV *key = hv_iterkeysv(entry);
            STRLEN key_len;
            const char *key_bytes = SvPV(key, key_len);
            U32 option_id = srl_encoder_option_id(aTHX_ options, SRL_ENC_OPT_COUNT,
                                                   known_option_heads, known_option_next,
                                                   HeHASH(entry), key_bytes, key_len);
            if (option_id == SRL_ENC_OPT_COUNT) {
                if (!unknown_option_keys)
                    unknown_option_keys = (AV *)sv_2mortal((SV *)newAV());
                av_push(unknown_option_keys, newSVsv(key));
                continue;
            }
            val = HeVAL(entry);
            switch (option_id) {
            case SRL_ENC_OPT_IDX_FLOAT_TYPE:
                {
                    STRLEN len;
                    const char *type = SvPV(val, len);
                    if (memEQs(type, len, "native")) {
                        native_float_requested = 1;
#if defined(USE_LONG_DOUBLE) && !defined(HAS_QUADMATH)
                        SRL_ENC_SET_OPTION(enc, SRL_F_USE_NATIVE_LONG_DOUBLE);
#endif
                    } else if (!memEQs(type, len, "std")) {
                        croak("Invalid float_type; expected std or native");
                    }
                }
                break;
            case SRL_ENC_OPT_IDX_NO_SHARED_HASHKEYS:
                if (SvTRUE(val))
                    SRL_ENC_RESET_OPTION(enc, SRL_F_SHARED_HASHKEYS);
                break;
            case SRL_ENC_OPT_IDX_PROTOCOL_VERSION:
                if (SvOK(val)) {
                    enc->protocol_version = SvUV(val);
                    if (enc->protocol_version < 1 || enc->protocol_version > SRL_PROTOCOL_VERSION)
                        croak("Specified Sereal protocol version (%"UVuf") is invalid",
                              (UV)enc->protocol_version);
                    protocol_version_set = 1;
                }
                break;
            case SRL_ENC_OPT_IDX_USE_PROTOCOL_V1:
                use_protocol_v1 = SvTRUE(val) ? 1 : 0;
                break;
            case SRL_ENC_OPT_IDX_CROAK_ON_BLESS:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_CROAK_ON_BLESS);
                break;
            case SRL_ENC_OPT_IDX_REFUSE_OBJECTS:
                refuse_objects_set = 1;
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_REFUSE_OBJECTS);
                break;
            case SRL_ENC_OPT_IDX_PARANOID:
                paranoid = SvTRUE(val) ? 1 : 0;
                break;
            case SRL_ENC_OPT_IDX_NO_BLESS_OBJECTS:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_NO_BLESS_OBJECTS);
                break;
            case SRL_ENC_OPT_IDX_FREEZE_CALLBACKS:
                if (SvTRUE(val))
                    want_freeze = 1;
                break;
            case SRL_ENC_OPT_IDX_FREEZE_ALLOW_CLASSES:
                freeze_allow_classes_value = val;
                break;
            case SRL_ENC_OPT_IDX_ALLOW_CLASSES:
                allow_classes_value = val;
                break;
            case SRL_ENC_OPT_IDX_TRACK_CLASSES:
                track_classes_value = val;
                break;
            case SRL_ENC_OPT_IDX_FREEZE_DENY_ACTION:
                if (SvOK(val)) {
                    STRLEN len;
                    const char *action = SvPV(val, len);
                    if (memEQs(action, len, "serialize"))
                        SRL_ENC_SET_OPTION(enc, SRL_F_FREEZE_DENY_SERIALIZE);
                    else if (!memEQs(action, len, "croak"))
                        croak("The 'freeze_deny_action' option must be 'croak' or 'serialize'");
                }
                break;
            case SRL_ENC_OPT_IDX_COMPRESS:
                compression_set = 1;
                compression_format = SvIV(val);
                break;
            case SRL_ENC_OPT_IDX_SNAPPY:
                snappy = SvTRUE(val) ? 1 : 0;
                break;
            case SRL_ENC_OPT_IDX_SNAPPY_INCR:
                snappy_incr = SvTRUE(val) ? 1 : 0;
                break;
            case SRL_ENC_OPT_IDX_COMPRESS_LEVEL:
                compress_level_value = val;
                break;
            case SRL_ENC_OPT_IDX_COMPRESS_THRESHOLD:
                compress_threshold_value = val;
                break;
            case SRL_ENC_OPT_IDX_SNAPPY_THRESHOLD:
                snappy_threshold_value = val;
                break;
            case SRL_ENC_OPT_IDX_UNDEF_UNKNOWN:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_UNDEF_UNKNOWN);
                break;
            case SRL_ENC_OPT_IDX_STRINGIFY_UNKNOWN:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_STRINGIFY_UNKNOWN);
                break;
            case SRL_ENC_OPT_IDX_WARN_UNKNOWN:
                if (SvTRUE(val)) {
                    SRL_ENC_SET_OPTION(enc, SRL_F_WARN_UNKNOWN);
                    if (SvIV(val) < 0)
                        SRL_ENC_SET_OPTION(enc, SRL_F_NOWARN_UNKNOWN_OVERLOAD);
                }
                break;
            case SRL_ENC_OPT_IDX_SORT_KEYS:
                sort_keys_value = val;
                break;
            case SRL_ENC_OPT_IDX_CANONICAL_REFS:
                canonical_refs_value = val;
                break;
            case SRL_ENC_OPT_IDX_CANONICAL:
                canonical_value = val;
                break;
            case SRL_ENC_OPT_IDX_ALIASED_DEDUPE_STRINGS:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_ALIASED_DEDUPE_STRINGS | SRL_F_DEDUPE_STRINGS);
                break;
            case SRL_ENC_OPT_IDX_DEDUPE_STRINGS:
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_DEDUPE_STRINGS);
                break;
            case SRL_ENC_OPT_IDX_MAX_RECURSION_DEPTH:
                max_recursion_depth_set = 1;
                if (SvTRUE(val)) {
                    enc->max_recursion_depth = SvUV(val);
                    enc->default_recursion_depth = 0;
                }
                break;
            case SRL_ENC_OPT_IDX_USE_STANDARD_DOUBLE:
                use_standard_double_set = 1;
                if (SvTRUE(val))
                    SRL_ENC_SET_OPTION(enc, SRL_F_USE_STANDARD_DOUBLE);
                break;
            case SRL_ENC_OPT_IDX_UNKNOWN_OPTION_POLICY:
                unknown_option_policy_value = val;
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_POLICY:
                checksum_policy_value = val;
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_KEY:
                srl_set_checksum_key(aTHX_ &checksum_key, val);
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_MODE:
                srl_set_checksum_mode(aTHX_ &checksum_mode,
                                      srl_checksum_mode_from_sv(aTHX_ val, "checksum_mode"));
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_KEY_V1:
                srl_set_checksum_key(aTHX_ &checksum_key, val);
                srl_set_checksum_mode(aTHX_ &checksum_mode, SRL_CHECKSUM_MODE_V1);
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_KEY_V2:
                srl_set_checksum_key(aTHX_ &checksum_key, val);
                srl_set_checksum_mode(aTHX_ &checksum_mode, SRL_CHECKSUM_MODE_V2);
                break;
            case SRL_ENC_OPT_IDX_CHECKSUM_KEY_V3:
                srl_set_checksum_key(aTHX_ &checksum_key, val);
                srl_set_checksum_mode(aTHX_ &checksum_mode, SRL_CHECKSUM_MODE_V3);
                break;
            default:
                croak("Internal error: unhandled Encoder option ID %u", (unsigned int)option_id);
            }
        }
    }

    /* Traverse nested allow-lists after the options loop: the allow-list
     * may be the options hash itself, whose iterator must not be reset. */
    val = freeze_allow_classes_value;
    if ( val && SvOK(val) ) {
        srl_set_class_allow_list(aTHX_ val, "freeze_allow_classes",
                                 &enc->freeze_allow_hash, &enc->freeze_allow_cb);
        want_freeze = 1;
    }
    val = allow_classes_value;
    if (val && SvOK(val))
        srl_set_class_allow_list(aTHX_ val, "allow_classes",
                                 &enc->allow_hash, &enc->allow_cb);
    val = track_classes_value;
    if (val && SvOK(val)) {
        SV *rv = SvROK(val) ? SvRV(val) : NULL;
        if (!rv || SvTYPE(rv) != SVt_PVHV)
            croak("The 'track_classes' option must be a hash ref");
        enc->track_classes = (HV *)SvREFCNT_inc(rv);
    }

    if (paranoid) {
        if (!max_recursion_depth_set)
            enc->max_recursion_depth = enc->default_recursion_depth = PARANOID_MAX_RECUR_DEPTH;
        if (!use_standard_double_set && !native_float_requested)
            SRL_ENC_SET_OPTION(enc, SRL_F_USE_STANDARD_DOUBLE);
        if (!refuse_objects_set && !enc->allow_hash && !enc->allow_cb)
            SRL_ENC_SET_OPTION(enc, SRL_F_REFUSE_OBJECTS);
        if (!unknown_option_policy_value)
            unknown_option_policy_value = sv_2mortal(newSVpvs("die"));
    }

    srl_handle_unknown_option_keys(aTHX_ unknown_option_keys, unknown_option_policy_value,
                                    "Sereal::Encoder", "Sereal::Encoder::UnknownOptionPolicy");

    if (!protocol_version_set && use_protocol_v1)
        enc->protocol_version = 1;
    if (want_freeze) {
        if (enc->protocol_version < 2)
            croak("FREEZE/THAW callbacks require Sereal protocol version 2 or later");
        if (SRL_ENC_HAVE_OPTION(enc, SRL_F_NO_BLESS_OBJECTS))
            croak("The no_bless_objects option is mutually exclusive "
                  "with freeze support (freeze_callbacks / freeze_allow_classes)");
        SRL_ENC_SET_OPTION(enc, SRL_F_ENABLE_FREEZE_SUPPORT);
        enc->sereal_string_sv = newSVpvs("Sereal");
    }
    if (SRL_ENC_HAVE_OPTION(enc, SRL_F_UNDEF_UNKNOWN)
            && SRL_ENC_HAVE_OPTION(enc, SRL_F_STRINGIFY_UNKNOWN))
        croak("'undef_unknown' and 'stringify_unknown' options are mutually exclusive");

    val = sort_keys_value ? sort_keys_value : canonical_value;
    if (val && SvTRUE(val)) {
        SRL_ENC_SET_OPTION(enc, SRL_F_SORT_KEYS);
        if (SvIV(val) > 1) {
            SRL_ENC_SET_OPTION(enc, SRL_F_SORT_KEYS_PERL);
            if (SvIV(val) > 2)
                SRL_ENC_SET_OPTION(enc, SRL_F_SORT_KEYS_PERL_REV);
        }
    }
    val = canonical_refs_value ? canonical_refs_value : canonical_value;
    if (val && SvTRUE(val))
        SRL_ENC_SET_OPTION(enc, SRL_F_CANONICAL_REFS);

    if (!compression_set && (snappy_incr || snappy))
        compression_format = 1;
    switch (compression_format) {
    case 0:
        break;
    case 1:
        if (compression_set || snappy_incr || enc->protocol_version > 1)
            SRL_ENC_SET_OPTION(enc, SRL_F_COMPRESS_SNAPPY_INCREMENTAL);
        else
            SRL_ENC_SET_OPTION(enc, SRL_F_COMPRESS_SNAPPY);
        break;
    case 2:
        if (enc->protocol_version < 3)
            croak("Zlib compression was introduced in protocol version 3 and you are asking for only version %i", (int)enc->protocol_version);
        SRL_ENC_SET_OPTION(enc, SRL_F_COMPRESS_ZLIB);
        enc->compress_level = MZ_DEFAULT_COMPRESSION;
        if (compress_level_value && SvTRUE(compress_level_value)) {
            IV level = SvIV(compress_level_value);
            if (expect_false(level < 1 || level > 10))
                croak("'compress_level' needs to be between 1 and 9");
            enc->compress_level = level;
        }
        break;
    case 3:
        if (enc->protocol_version < 4)
            croak("zstd compression was introduced in protocol version 4 and you are asking for only version %i", (int)enc->protocol_version);
        SRL_ENC_SET_OPTION(enc, SRL_F_COMPRESS_ZSTD);
        enc->compress_level = 3;
        if (compress_level_value && SvTRUE(compress_level_value)) {
            IV level = SvIV(compress_level_value);
            if (expect_false(level < 1 || level > 22))
                croak("'compress_level' needs to be between 1 and 22");
            enc->compress_level = level;
        }
        break;
    default:
        croak("Invalid Sereal compression format");
    }
    if (compression_format) {
        enc->compress_threshold = 1024;
        if (compress_threshold_value && SvOK(compress_threshold_value))
            enc->compress_threshold = SvIV(compress_threshold_value);
        else if (compression_format == 1 && snappy_threshold_value && SvOK(snappy_threshold_value))
            enc->compress_threshold = SvIV(snappy_threshold_value);
    }

    if (SRL_ENC_HAVE_OPTION(enc, SRL_F_USE_NATIVE_LONG_DOUBLE)
        && SRL_ENC_HAVE_OPTION(enc, SRL_F_USE_STANDARD_DOUBLE))
        croak("float_type 'native' and use_standard_double are mutually exclusive");

    /* Paranoid requires authentication unless the caller explicitly
     * selects another policy. Package defaults cannot weaken it. */
    if (paranoid && (!checksum_policy_value || !SvOK(checksum_policy_value)))
        checksum_policy_value = sv_2mortal(newSVpvs("require_key"));
    enc->checksum_policy = srl_get_checksum_policy(aTHX_ checksum_policy_value, "Sereal::Encoder::ChecksumPolicy");
    if (checksum_mode == SRL_CHECKSUM_MODE_UNSET)
        checksum_mode = srl_get_default_checksum_mode(aTHX_ "Sereal::Encoder::ChecksumMode",
                                                      SRL_CHECKSUM_MODE_V3);
    if (!checksum_key)
        checksum_key = srl_get_default_checksum_key(aTHX_ "Sereal::Encoder::DefaultKey");
    if (checksum_mode == SRL_CHECKSUM_MODE_NONE)
        checksum_key = NULL;
    srl_validate_checksum_key(aTHX_ checksum_key, "checksum_key", enc->checksum_policy);
    srl_validate_checksum_required_key(aTHX_ checksum_key, enc->checksum_policy);
    srl_validate_checksum_required_mode(aTHX_ checksum_mode, enc->checksum_policy);
    if (checksum_key && SvOK(checksum_key)) {
        STRLEN key_len;
        char *key = SvPVbyte(checksum_key, key_len);
        if (key_len != sizeof(enc->checksum_key)) {
            if (key_len < sizeof(enc->checksum_key))
                warn("The 'checksum_key' key is shorter than 16 bytes; padding with nulls. Use Sereal::Encoder::prepare_checksum_key() to normalize it");
            else
                warn("The 'checksum_key' key is longer than 16 bytes; extra bytes are ignored and may contain unused entropy. Use Sereal::Encoder::prepare_checksum_key() to normalize it");
        }
        if (enc->protocol_version < 6)
            croak("The 'checksum_key' option requires Sereal protocol version 6 or later");
        Zero(enc->checksum_key, sizeof(enc->checksum_key), U8);
        Copy(key, enc->checksum_key,
             key_len < sizeof(enc->checksum_key) ? key_len : sizeof(enc->checksum_key), U8);
        enc->checksum_key_set = 1;
        enc->siphash_version = checksum_mode - 1;
    }

    DEBUG_ASSERT_BUF_SANE(&enc->buf);
    SRL_ENC_SET_OPTION(enc, SRL_F_REUSE_ENCODER);
    LEAVE;
    SRL_ENC_RESET_OPTION(enc, SRL_F_REUSE_ENCODER);
    return enc;
}

/* clone an encoder without current state */
srl_encoder_t *
srl_build_encoder_struct_alike(pTHX_ srl_encoder_t *proto)
{
    srl_encoder_t *enc;
    enc = srl_empty_encoder_struct(aTHX);

    /* Copy the configuration-type, non-ephemeral attributes */
    enc->flags = proto->flags;
    enc->max_recursion_depth = proto->max_recursion_depth;
    enc->default_recursion_depth = proto->default_recursion_depth;
    enc->recursion_stack[0] = proto->recursion_stack[0];
    enc->recursion_stack[1] = proto->recursion_stack[1];
    enc->compress_threshold = proto->compress_threshold;
    enc->compress_level = proto->compress_level;
    enc->zstd_cctx = NULL;
    if (expect_false(SRL_ENC_HAVE_OPTION(enc, SRL_F_ENABLE_FREEZE_SUPPORT))) {
        enc->sereal_string_sv = newSVpvs("Sereal");
    }
    /* freeze allow-list is immutable config; share it with the clone. */
    if (proto->freeze_allow_hash) {
        enc->freeze_allow_hash = proto->freeze_allow_hash;
        SvREFCNT_inc((SV*)enc->freeze_allow_hash);
    }
    if (proto->freeze_allow_cb) {
        enc->freeze_allow_cb = proto->freeze_allow_cb;
        SvREFCNT_inc(enc->freeze_allow_cb);
    }
    if (proto->allow_hash) {
        enc->allow_hash = proto->allow_hash;
        SvREFCNT_inc((SV*)enc->allow_hash);
    }
    if (proto->allow_cb) {
        enc->allow_cb = proto->allow_cb;
        SvREFCNT_inc(enc->allow_cb);
    }
    if (proto->track_classes) {
        enc->track_classes = proto->track_classes;
        SvREFCNT_inc((SV*)enc->track_classes);
    }
    enc->protocol_version = proto->protocol_version;
    enc->checksum_key_set = proto->checksum_key_set;
    enc->checksum_policy = proto->checksum_policy;
    enc->siphash_version = proto->siphash_version;
    Copy(proto->checksum_key, enc->checksum_key, sizeof(enc->checksum_key), U8);
    enc->scratch_sv= newSViv(0);
    DEBUG_ASSERT_BUF_SANE(&enc->buf);
    return enc;
}

SRL_STATIC_INLINE PTABLE_t *
srl_init_string_hash(srl_encoder_t *enc)
{
    enc->str_seenhash = PTABLE_new_size(4);
    return enc->str_seenhash;
}

SRL_STATIC_INLINE PTABLE_t *
srl_init_ref_hash(srl_encoder_t *enc)
{
    enc->ref_seenhash = PTABLE_new_size(4);
    return enc->ref_seenhash;
}

SRL_STATIC_INLINE PTABLE_t *
srl_init_weak_hash(srl_encoder_t *enc)
{
    enc->weak_seenhash = PTABLE_new_size(3);
    return enc->weak_seenhash;
}

SRL_STATIC_INLINE PTABLE_t *
srl_init_freezeobj_svhash(srl_encoder_t *enc)
{
    enc->freezeobj_svhash = PTABLE_new_size(3);
    return enc->freezeobj_svhash;
}


void
srl_write_header(pTHX_ srl_encoder_t *enc, SV *user_header_src, const U32 compress_flags)
{
    /* 4th to 8th bit are flags. Using 4th for snappy flag. FIXME needs to go in spec. */

    U8 flags= srl_get_compression_header_flag(compress_flags);
    const U8 version_and_flags = (U8)enc->protocol_version | flags;

    /* 4 byte magic string + proto version
     * + potentially uncompressed size varint
     * +  1 byte varint that indicates zero-length header */
    BUF_SIZE_ASSERT(&enc->buf, sizeof(SRL_MAGIC_STRING) + 1 + 1);
    if (expect_true( enc->protocol_version > 2 ))
      srl_buf_cat_str_s_nocheck(&enc->buf, SRL_MAGIC_STRING_HIGHBIT);
    else
      srl_buf_cat_str_s_nocheck(&enc->buf, SRL_MAGIC_STRING);
    srl_buf_cat_char_nocheck(&enc->buf, version_and_flags);
    if (user_header_src == NULL) {
        srl_buf_cat_char_nocheck(&enc->buf, '\0'); /* variable header length (0 right now) */
    }
    else {
        STRLEN user_data_len;

        if (expect_false( enc->protocol_version < 2 ))
            croak("Cannot serialize user header data in Sereal protocol V1 mode!");

        /* Allocate tmp buffer for swapping if necessary,
         * will be cleaned up automatically */
        if (enc->tmp_buf.start == NULL) {
            if (expect_false(srl_buf_init_buffer(aTHX_ &enc->tmp_buf, INITIALIZATION_SIZE) != 0))
                croak("Out of memory");
        }

        /* Write document body (for header) into separate buffer */
        srl_buf_swap_buffer(aTHX_ &enc->tmp_buf, &enc->buf);
        SRL_ENC_UPDATE_BODY_POS(enc);
        enc->encoding_header = 1;
        srl_dump_sv(aTHX_ enc, user_header_src);
        enc->encoding_header = 0;
        srl_fixup_weakrefs(aTHX_ enc); /* more bodies to follow */
        srl_clear_seen_hashes(aTHX_ enc); /* more bodies to follow */

        /* Swap main buffer back in, encode header length&bitfield, copy user header data */
        user_data_len = BUF_POS_OFS(&enc->buf);
        srl_buf_swap_buffer(aTHX_ &enc->buf, &enc->tmp_buf);

        if (expect_false((size_t)user_data_len > SRL_BUF_MAX_SIZE - (size_t)(1 + SRL_MAX_VARINT_LENGTH)))
            croak("Sereal output buffer is too large");
        BUF_SIZE_ASSERT(&enc->buf, user_data_len + 1 + SRL_MAX_VARINT_LENGTH); /* +1 for bit field, +X for header len */

        /* Encode header length */
        srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, 0, (UV)(user_data_len + 1)); /* +1 for bit field */
        /* Encode bitfield */
        srl_buf_cat_char_nocheck(&enc->buf, '\1');
        /* Copy user header data */
        Copy(enc->tmp_buf.start, enc->buf.pos, user_data_len, char);
        enc->buf.pos += user_data_len;

        enc->tmp_buf.pos = enc->tmp_buf.start; /* reset tmp buffer just to be clean */
    }
}

/* The following is to handle the fact that under normal build options
 * VC6 will compare all floating point at 80 bits of precision, regardless
 * regardless of the type.
 * By setting the vars to "volatile" we avoid this behavior.
 * Hopefully this fixes various remaining Win32 test failures we see.
 *
 * Note this patch could not have been written without Bulk88's help.
 * Thanks a lot man!
 *
 * Comment from Bulk88:
 * -O1 and -O2 tested and both of those 2 "failed"
 * -Op - Improve Float Consistency does not have the bug
 * Problem not seen in VC 2003
 * I (Bulk88) don't have a VC 2002 to test v13 officially
 *
 */
#if defined(_MSC_VER)
#   if _MSC_VER < 1300
#       define MS_VC6_WORKAROUND_VOLATILE volatile
#   else
#       define MS_VC6_WORKAROUND_VOLATILE
#   endif
#else
#   define MS_VC6_WORKAROUND_VOLATILE
#endif


/* Native values are copied only after the caller selects that representation
 * or a legacy protocol requires it. Known x87 padding can be cleared; opaque
 * layouts deliberately retain raw storage because their padding is unknown. */
SRL_STATIC_INLINE void
srl_dump_native_nv(pTHX_ srl_encoder_t *enc, NV nv, U8 tag)
{
    BUF_SIZE_ASSERT(&enc->buf, 1 + sizeof(nv));
    srl_buf_cat_char_nocheck(&enc->buf, tag);
    Copy((char *)&nv, enc->buf.pos, sizeof(nv), char);
#if defined(USE_LONG_DOUBLE) && !defined(HAS_QUADMATH)
    if ((srl_native_long_double_format() & 127) == SRL_LD_X87)
        memset(enc->buf.pos + 10, 0, sizeof(nv) - 10);
#endif
    enc->buf.pos += sizeof(nv);
}

/* Code for serializing floats */
SRL_STATIC_INLINE void
srl_dump_nv(pTHX_ srl_encoder_t *enc, SV *src)
{
    NV nv= SvNV_nomg(src);
    MS_VC6_WORKAROUND_VOLATILE float f;
    MS_VC6_WORKAROUND_VOLATILE double d;
    /* An unidentified native representation must not depend on our ability
     * to produce compact IEEE values. Raw output avoids those conversions
     * and preserves same-ABI round trips even when the layout is unnamed. */
    if (enc->protocol_version >= 7 && !enc->encoding_header
        && SRL_ENC_HAVE_OPTION(enc, SRL_F_USE_NATIVE_LONG_DOUBLE)
        && !srl_native_long_double_format()) {
        srl_dump_native_nv(aTHX_ enc, nv, SRL_HDR_LONG_DOUBLE);
        return;
    }
    f = (float)nv;
    d = (double)nv;
#ifdef HAS_QUADMATH
#define LONG_FLOAT_MIN_VER 5
#else
#define LONG_FLOAT_MIN_VER 4
#endif
    /* Compact IEEE representations retain exact values without the cost of
     * extended storage. Wider values use portable binary128 unless native
     * output was selected or the requested legacy protocol predates it. */
    if ( f == nv || nv != nv ) {
        BUF_SIZE_ASSERT(&enc->buf, 1 + sizeof(f)); /* tag + payload */
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_FLOAT);
        if (enc->protocol_version >= 7)
            srl_copy_float_little_endian(aTHX_ enc->buf.pos, (const U8 *)&f);
        else
            Copy((char *)&f, enc->buf.pos, sizeof(f), char);
        enc->buf.pos += sizeof(f);
    } else if (
        !HAS_LONG_FLOAT ||
        d == nv ||
        SRL_ENC_HAVE_OPTION(enc,SRL_F_USE_STANDARD_DOUBLE) ||
        (enc->protocol_version < LONG_FLOAT_MIN_VER)
    ) {
        BUF_SIZE_ASSERT(&enc->buf, 1 + sizeof(d)); /* tag + payload */
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_DOUBLE);
        if (enc->protocol_version >= 7)
            srl_copy_double_little_endian(aTHX_ enc->buf.pos, (const U8 *)&d);
        else
            Copy((char *)&d, enc->buf.pos, sizeof(d), char);
        enc->buf.pos += sizeof(d);
    } else if (enc->protocol_version >= 7
               && (!SRL_ENC_HAVE_OPTION(enc, SRL_F_USE_NATIVE_LONG_DOUBLE) || enc->encoding_header)) {
        BUF_SIZE_ASSERT(&enc->buf, 17);
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_FLOAT_128);
        srl_nv_to_binary128(nv, enc->buf.pos);
        enc->buf.pos += 16;
    } else {
        assert(HAS_LONG_FLOAT);
#ifdef HAS_QUADMATH
        srl_dump_native_nv(aTHX_ enc, nv, SRL_HDR_FLOAT_128);
#else
        srl_dump_native_nv(aTHX_ enc, nv, SRL_HDR_LONG_DOUBLE);
#endif
    }
}


/* Code for serializing any SINGLE integer type */
SRL_STATIC_INLINE void
srl_dump_ivuv(pTHX_ srl_encoder_t *enc, SV *src)
{
    char hdr;
    /* TODO for the time being, we just won't ever use NUMLIST types because that's
     *      a fair amount of extra implementation work. The decoders won't care and
     *      we're just wasting some space. */
    /* TODO optimize! */

    /* Entry contract: CALL_SRL_DUMP_SV's fast path passes nonmagical scalars;
     * srl_dump_sv's general path runs srl_getmagic first when needed. If src
     * is still magical, sign and payload must use that cached value: another
     * FETCH could return something different. Use _nomg conversions here.
     * They suppress FETCH, but may still do numeric conversion. A private
     * integer cache is also valid after FETCH: older Perls may leave only
     * that cache set, and converting its UV through IV loses the sign. */
    if (expect_true( (SvIOKp(src) && SvIsUV(src))
                    || (SvIOKp(src) ? SvIVX(src) : SvIV_nomg(src)) >= 0 )) {
        /* A cached IV is already known nonnegative here. Read its
         * slot directly instead of asking Perl to convert a signed IV to UV.
         * Keep conversion for SVs without a cached integer. */
        const UV num = SvIOKp(src)
                       ? (SvIsUV(src) ? SvUVX(src) : (UV)SvIVX(src))
                       : SvUV_nomg(src);
        if (num <= 15) {
            /* encodable as POS */
            hdr = SRL_HDR_POS_LOW | (unsigned char)num;
            srl_buf_cat_char(&enc->buf, hdr);
        }
        else {
            srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_VARINT, num);
        }
    }
    else {
        const IV num = SvIOKp(src) ? SvIVX(src) : SvIV_nomg(src);
        if (num >= -16) {
            /* encodable as NEG */
            hdr = SRL_HDR_NEG_LOW | ((unsigned char)num + 32);
            srl_buf_cat_char(&enc->buf, hdr);
        }
        else {
            if (enc->protocol_version >= 6) {
                /* NEG_VARINT stores the absolute value as an unsigned varint. */
                const UV magnitude = (UV)(-(num + 1)) + 1;
                srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_NEG_VARINT, magnitude);
            } else {
                /* Protocol versions through 5 use ZIGZAG for large negatives. */
                srl_buf_cat_zigzag(aTHX_ &enc->buf, SRL_HDR_ZIGZAG, num);
            }
        }
    }
}

/* Check either class allow-list. Only freeze_allow_classes passes the object
 * as a second predicate argument; allowed_classes matches Decoder's API. */
SRL_STATIC_INLINE int
srl_class_allowed(pTHX_ srl_encoder_t *enc, HV *allow_hash, SV *allow_cb,
                  HV *stash, SV *src, SV *referent, int with_object)
{
    const char *classname;
    STRLEN classname_len;
    int is_utf8;

    if (!allow_hash && !allow_cb)
        return 1; /* no allow-list configured: allow everything */

    classname = HvNAME_get(stash);
    classname_len = HvNAMELEN_get(stash);
#if PERL_VERSION >= 16
    is_utf8 = HvNAMEUTF8(stash) ? 1 : 0;
#else
    is_utf8 = 0;
#endif

    if (allow_hash) {
        return hv_exists(allow_hash, classname,
                         is_utf8 ? -(I32)classname_len : (I32)classname_len) ? 1 : 0;
    }
    else {
        /* allowed_classes receives the name; freeze_allow_classes also
         * receives the object, retaining its established API. */
        int allowed = 0;
        int count;
        SV *name_sv;
        dSP;

        ENTER;
        SAVETMPS;
        PUSHMARK(SP);
        EXTEND(SP, with_object ? 2 : 1);
        name_sv = sv_2mortal(newSVpvn(classname, classname_len));
        if (is_utf8) SvUTF8_on(name_sv);
        PUSHs(name_sv);
        if (with_object)
            PUSHs(src);
        PUTBACK;
        srl_callback_begin(aTHX_ enc, src, referent);
        count = call_sv(allow_cb, G_SCALAR);
        SPAGAIN;
        if (count >= 1) {
            SV *res = POPs;
            allowed = SvTRUE(res) ? 1 : 0;
        }
        /* Boolean overload may execute user code just like the predicate. */
        srl_callback_end(aTHX_ enc);
        PUTBACK;
        FREETMPS;
        LEAVE;
        return allowed;
    }
}

/* Dumps the tag and class name of an object doing all necessary callbacks or
 * exception-throwing.
 * The provided SV must already have been identified as a Perl object
 * using sv_isobject().
 * If the return value is not NULL, then it's the actual object content that
 * needs to be serialized by the caller. */
static SRL_NOINLINE SV *
srl_get_frozen_object(pTHX_ srl_encoder_t *enc, SV *src, SV *referent)
{
    assert(SvROK(src) && SvOBJECT(referent));

    /* Check for FREEZE support */
    if (expect_false( SRL_ENC_HAVE_OPTION(enc, SRL_F_ENABLE_FREEZE_SUPPORT) )) {
        HV *stash = SvSTASH(referent);
        GV *method = NULL;
        assert(stash != NULL);
        method = gv_fetchmethod_autoload(stash, "FREEZE", 0);

        if (expect_false( method != NULL )) {
            SV *replacement= NULL;
            PTABLE_t *freezeobj_svhash;
            CV *freeze_cv = GvCV(method);
            /* Weak RVs do not contribute to the referent's refcount. Capture
             * this before a predicate can clear the last ordinary owner or
             * overwrite src; our keepalive may then be its only reference. */
            const int may_have_frozen = SvREFCNT(referent) > 1 || SvWEAKREF(src);

            /* The callback guard retains src and its original referent for
             * either user-code entry. Do not also retain them on the save
             * stack: that duplicates ownership and defeats the cache's
             * unshared-referent shortcut below. */
            /* The predicate may delete or replace the method's glob too. */
            SvREFCNT_inc_simple_void_NN((SV *)freeze_cv);
            SAVEFREESV((SV *)freeze_cv);

            /* Enforce the freeze allow-list (if any). A disallowed class either
             * croaks (default) or is serialized normally (freeze_deny_action
             * => 'serialize'), which we signal by returning NULL here. */
            if (expect_false( !srl_class_allowed(aTHX_ enc,
                    enc->freeze_allow_hash, enc->freeze_allow_cb,
                    stash, src, referent, 1) )) {
                if (SRL_ENC_HAVE_OPTION(enc, SRL_F_FREEZE_DENY_SERIALIZE))
                    return NULL;
                croak("FREEZE not allowed for class '%s' (not in freeze_allow_classes)",
                      HvNAME(stash));
            }

            freezeobj_svhash = SRL_GET_FREEZEOBJ_SVHASH(enc);
            if (may_have_frozen) {
                replacement= (SV *) PTABLE_fetch(freezeobj_svhash, referent);
            }
            if (!replacement) {
                int count;
                dSP;

                ENTER;
                SAVETMPS;
                PUSHMARK(SP);

                EXTEND(SP, 2);
                PUSHs(src);
                PUSHs(enc->sereal_string_sv); /* not NULL if SRL_F_ENABLE_FREEZE_SUPPORT is set */
                replacement= (SV*)newAV();
                PTABLE_store(freezeobj_svhash, referent, replacement);

                PUTBACK;
                srl_callback_begin(aTHX_ enc, src, referent);
                count = call_sv((SV *)freeze_cv, G_ARRAY);
                srl_callback_end(aTHX_ enc);
                /* TODO explore method lookup caching */
                SPAGAIN;

                while ( count-- > 0) {
                    SV *tmp = POPs;
                    SvREFCNT_inc(tmp);
                    if (!av_store((AV*)replacement,count,tmp))
                        croak("Failed to push value into array");
                }

                PUTBACK;
                FREETMPS;
                LEAVE;
            }
            return replacement;
        }
    }
    return NULL;

}

/* Count serialized object tags, including OBJECTV and frozen forms. REFP
 * references have no class tag and are not counted. */
SRL_STATIC_INLINE void
srl_track_class(pTHX_ srl_encoder_t *enc, const HV *stash)
{
    const char *name;
    STRLEN len;
    int is_utf8;
    SV **count;
    if (!enc->track_classes)
        return;
    name = HvNAME_get(stash);
    len = HvNAMELEN_get(stash);
#if PERL_VERSION >= 16
    is_utf8 = HvNAMEUTF8(stash) ? 1 : 0;
#else
    is_utf8 = 0;
#endif
    count = hv_fetch(enc->track_classes, name,
                     is_utf8 ? -(I32)len : (I32)len, 1);
    if (!count)
        croak("Could not update track_classes");
    sv_inc(*count);
}

/* Outputs a bless header and the class name (as some form of string or COPY).
 * Caller then has to output the actual reference payload.
 * If it returns 1 it means the classname was written out and should NOT
 * be overwritten by the ref rewrite logic (which handles REFP).
 * If it returns 0 it means no classname was output. */
static SRL_NOINLINE int
srl_dump_classname(pTHX_ srl_encoder_t *enc, SV *referent, SV *replacement)
{
    /* Check that we actually want to support objects */
    if (expect_false( SRL_ENC_HAVE_OPTION(enc, SRL_F_CROAK_ON_BLESS)) ) {
        croak("Attempted to serialize blessed reference. Serializing objects "
                "using Sereal::Encoder was explicitly disabled using the "
                "'croak_on_bless' option.");
    } else if (expect_false( SRL_ENC_HAVE_OPTION(enc, SRL_F_NO_BLESS_OBJECTS) )) {
        return 0;
    } else {
        const HV *stash = SvSTASH(referent);
        PTABLE_t *string_seenhash = SRL_GET_STR_PTR_SEENHASH(enc);
        svtype svt= SvTYPE(referent);
        int is_av_or_hv= (svt == SVt_PVAV || svt== SVt_PVHV);
        ptrdiff_t oldoffset= is_av_or_hv
                           ? 0
                           : (ptrdiff_t)PTABLE_fetch(string_seenhash, SRL_CLASS_ID(referent));

        if (oldoffset) {
            return 0;
        } else {
            svt= replacement ? SvTYPE(replacement) : SvTYPE(referent);
            if (SRL_UNSUPPORTED_SvTYPE(svt)) {
                return 0;
            }
            oldoffset= (ptrdiff_t)PTABLE_fetch(string_seenhash, SRL_CLASS_ID(stash));
        }

        if (oldoffset != 0) {
            /* Issue COPY instead of literal class name string */
            srl_buf_cat_varint(aTHX_ &enc->buf,
                                     expect_false(replacement) ? SRL_HDR_OBJECTV_FREEZE : SRL_HDR_OBJECTV,
                                     (UV)oldoffset);
        }
        else {
            const char *class_name = HvNAME_get(stash);
            const size_t len = HvNAMELEN_get(stash);

            /* First save this new string (well, the HV * that it is represented by) into the string
             * dedupe table.
             * By saving the ptr to the HV, we only dedupe class names with class names, though
             * this seems a small price to pay for not having to keep a full string table.
             * At least, we can safely use the same PTABLE to store the ptrs to hashkeys since
             * the set of pointers will never collide.
             * /me bows to Yves for the delightfully evil hack. */
            srl_buf_cat_char(&enc->buf, expect_false(replacement) ? SRL_HDR_OBJECT_FREEZE : SRL_HDR_OBJECT);

            /* remember current offset before advancing it */
            PTABLE_store(string_seenhash, SRL_CLASS_ID(stash), INT2PTR(void *, BODY_POS_OFS(&enc->buf)));
            if (SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS))
                srl_callback_hold(aTHX_ enc, (SV *)stash);

            /* HvNAMEUTF8 not in older perls and it would be 0 for those anyway */
#if PERL_VERSION >= 16
            srl_dump_pv(aTHX_ enc, class_name, len, HvNAMEUTF8(stash));
#else
            srl_dump_pv(aTHX_ enc, class_name, len, 0);
#endif
        }
        /* A repeated aggregate may have had this header written only to be
         * replaced with REFP when its referent is reached below. */
        if (!enc->ref_seenhash || !PTABLE_fetch(enc->ref_seenhash, referent))
            srl_track_class(aTHX_ enc, stash);
        if (is_av_or_hv) {
            return 0;
        } else {
            /* use the string_seenhash to track which items we have seen before */
            PTABLE_store(string_seenhash, SRL_CLASS_ID(referent), INT2PTR(void *, BODY_POS_OFS(&enc->buf)));
            if (SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS))
                srl_callback_hold(aTHX_ enc, referent);
            return 1;
        }
    }
    return 0;
}


/* Prepare encoder for encoding: Clone if already in use since
 * encoders aren't "reentrant". Set as in use and register cleanup
 * routine with Perl. */
SRL_STATIC_INLINE srl_encoder_t *
srl_prepare_encoder(pTHX_ srl_encoder_t *enc)
{
    /* Check whether encoder is in use and create a new one on the
     * fly if necessary. Should only happen in edge cases such as
     * FREEZE hooks that serialize things using the same encoder
     * object. */
    if (SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_DIRTY)) {
        srl_encoder_t * const proto = enc;
        enc = srl_build_encoder_struct_alike(aTHX_ proto);
        SRL_ENC_RESET_OPTION(enc, SRL_F_REUSE_ENCODER);
    }
    /* Set to being in use */;
    SRL_ENC_SET_OPER_FLAG(enc, SRL_OF_ENCODER_DIRTY);

    /* Register our structure for cleanup when the current scope is left. The
     * entry holds a raw pointer with no reference to the Perl object that may
     * own the struct, so callers must ensure the scope it lands on ends before
     * that object can be released -- see the ENTER/LEAVE in Encoder.xs. */
    SAVEDESTRUCTOR_X(&srl_destructor_hook, (void *)enc);

    if (expect_false(enc->buf.start == NULL)) {
        if (expect_false(srl_buf_init_buffer(aTHX_ &enc->buf, INITIALIZATION_SIZE) != 0))
            croak("Out of memory");
    }

    return enc;
}

/* Selecting native output establishes a layout for the whole document.
 * Emit its declaration before traversing values, even if that traversal
 * eventually finds no extended value. A preliminary scan would add a second
 * walk and could invoke magic or callbacks before normal serialization.
 * Callers place this prefix inside the body so compression and checksums
 * cover the declaration together with the values that depend on it. */
SRL_STATIC_INLINE void
srl_write_declarations(pTHX_ srl_encoder_t *enc)
{
    if (enc->protocol_version >= 7
        && SRL_ENC_HAVE_OPTION(enc, SRL_F_USE_NATIVE_LONG_DOUBLE)) {
        BUF_SIZE_ASSERT(&enc->buf, 6);
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_EXTEND);
        srl_buf_cat_char_nocheck(&enc->buf, SRL_EXT_DECLARE);
        srl_buf_cat_char_nocheck(&enc->buf, 3); /* declaration payload length */
        srl_buf_cat_char_nocheck(&enc->buf, SRL_DECL_LONG_DOUBLE);
        srl_buf_cat_char_nocheck(&enc->buf, srl_native_long_double_declaration_format());
        srl_buf_cat_char_nocheck(&enc->buf, sizeof(long double));
    }
}

SRL_STATIC_INLINE srl_encoder_t *
srl_dump_data_structure(pTHX_ srl_encoder_t *enc, SV *src, SV *user_header_src)
{
    U32 compress_flags;
    ptrdiff_t sereal_header_len;

    enc = srl_prepare_encoder(aTHX_ enc);
    /* After srl_prepare_encoder(), so a FREEZE hook reusing this object
     * sizes the copy it gets, not the encoder still running above it. */
    srl_refresh_stack_limit(enc->default_recursion_depth, enc->recursion_stack,
                            &enc->max_recursion_depth);
    enc->encoding_header = 0;
    enc->root_src = src;
    enc->header_src = user_header_src;
    if (srl_checksum_required_mode(enc->checksum_policy) && !enc->checksum_key_set)
        croak("checksum_policy '%s' requires a checksum key to encode",
              srl_checksum_policy_name(enc->checksum_policy));
    compress_flags= SRL_ENC_HAVE_OPTION(enc, SRL_F_COMPRESS_FLAGS_MASK);

    if (expect_false(compress_flags))
    { /* Have some sort of compression */
        STRLEN uncompressed_body_length;

        /* Alas, have to write entire packet first since the header length
         * will determine offsets. */
        srl_write_header(aTHX_ enc, user_header_src, compress_flags);
        sereal_header_len = BUF_POS_OFS(&enc->buf);
        SRL_ENC_UPDATE_BODY_POS(enc);
        srl_write_declarations(aTHX_ enc);
        srl_dump_sv(aTHX_ enc, src);
        srl_fixup_weakrefs(aTHX_ enc);
        assert(BUF_POS_OFS(&enc->buf) > sereal_header_len);
        uncompressed_body_length = BUF_POS_OFS(&enc->buf) - sereal_header_len;

        if (uncompressed_body_length < (STRLEN)enc->compress_threshold) {
            /* Don't bother with compression at all if we have less than $threshold bytes of payload */
            srl_reset_compression_header_flag(&enc->buf);
        }
        else { /* Do Snappy, zlib, or zstd compression of body */
            srl_compress_body_ctx(aTHX_ &enc->buf, sereal_header_len,
                                  compress_flags, enc->compress_level,
                                  &enc->snappy_workmem,
                                  SRL_ENC_HAVE_OPTION(enc, SRL_F_REUSE_ENCODER) ? &enc->zstd_cctx : NULL);

            SRL_ENC_UPDATE_BODY_POS(enc);
            DEBUG_ASSERT_BUF_SANE(&enc->buf);
        }
    } /* End of "want compression?" */
    else
    {
        srl_write_header(aTHX_ enc, user_header_src, compress_flags);
        sereal_header_len = BUF_POS_OFS(&enc->buf);
        SRL_ENC_UPDATE_BODY_POS(enc);
        srl_write_declarations(aTHX_ enc);
        srl_dump_sv(aTHX_ enc, src);
        srl_fixup_weakrefs(aTHX_ enc);
    }

    if (enc->checksum_key_set)
        srl_protect_packet(aTHX_ enc, (size_t)sereal_header_len);

    /* NOT doing a
     *   SRL_ENC_RESET_OPER_FLAG(enc, SRL_OF_ENCODER_DIRTY);
     * here because we're relying on the SAVEDESTRUCTOR_X call. */
    return enc;
}

SV *
srl_dump_data_structure_mortal_sv(pTHX_ srl_encoder_t *enc, SV *src, SV *user_header_src, const U32 flags)
{
    assert(enc);
    enc = srl_dump_data_structure(aTHX_ enc, src, user_header_src);
    assert(enc->buf.start && enc->buf.pos && enc->buf.pos > enc->buf.start);

    if ( (flags || !SRL_ENC_HAVE_OPTION(enc, SRL_F_REUSE_ENCODER)
               || (size_t)BUF_SIZE(&enc->buf) > (size_t)SRL_ENC_BUF_REUSE_MAX_SIZE) &&
         (BUF_POS_OFS(&enc->buf) > 20 && BUF_SPACE(&enc->buf) < BUF_POS_OFS(&enc->buf)) )
    {
        /* Steal buffer if not wasting more than 2x memory (functional calls,
         * one-off clones, or reusable encoders whose buffer exceeded the reuse cap). */
        SV *sv;
        if (expect_false(BUF_SPACE(&enc->buf) < 1)) {
            const size_t pos_ofs_ = (size_t)BUF_POS_OFS(&enc->buf);
            if (expect_false(pos_ofs_ >= SRL_BUF_MAX_SIZE))
                croak("Sereal output buffer is too large");
            Renew(enc->buf.start, pos_ofs_ + 1, srl_buffer_char);
            if (expect_false(enc->buf.start == NULL))
                croak("Out of memory!");
            enc->buf.pos = enc->buf.start + pos_ofs_;
            enc->buf.end = enc->buf.start + pos_ofs_ + 1;
        }
        *enc->buf.pos = '\0'; /* terminate the PV without adding to the packet */
        sv = sv_2mortal(newSV_type(SVt_PV));
        SvPV_set(sv, (char *) enc->buf.start);
        SvLEN_set(sv, BUF_SIZE(&enc->buf));
        SvCUR_set(sv, BUF_POS_OFS(&enc->buf));
        SvPOK_on(sv);
        enc->buf.start = enc->buf.pos = enc->buf.end = enc->buf.body_pos = NULL;
        return sv;
    }

    return sv_2mortal(newSVpvn((char *)enc->buf.start, (STRLEN)BUF_POS_OFS(&enc->buf)));
}

SRL_STATIC_INLINE void
srl_fixup_weakrefs(pTHX_ srl_encoder_t *enc)
{
    PTABLE_t *weak_seenhash = SRL_GET_WEAK_SEENHASH_OR_NULL(enc);
    if (!weak_seenhash)
        return;

    {
        PTABLE_ITER_t *it = PTABLE_iter_new(weak_seenhash);
        PTABLE_ENTRY_t *ent;

        /* we now walk the weak_seenhash and set any tags it points
         * at to the PAD opcode, this basically turns the first weakref
         * we encountered into a normal ref when there is only a weakref
         * pointing at the structure. */
        while ( NULL != (ent = PTABLE_iter_next(it)) ) {
            const ptrdiff_t offset = (ptrdiff_t)ent->value;
            if ( offset ) {
                srl_buffer_char *pos = enc->buf.body_pos + offset;
                assert((*pos & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_WEAKEN);
                if (DEBUGHACK) warn("setting byte at offset %"UVuf" to PAD", (UV)offset);
                *pos = (srl_buffer_char)((*pos & SRL_HDR_TRACK_FLAG) | SRL_HDR_PAD);
            }
        }

        PTABLE_iter_free(it);
    }
}



static SRL_NOINLINE void
srl_dump_regexp(pTHX_ srl_encoder_t *enc, SV *sv)
{
    STRLEN left = 0;
    const char *fptr;
    char ch;
    U16 match_flags;
#ifdef MODERN_REGEXP
    REGEXP *re= SvRX(sv);
#else
    regexp *re = (regexp *)(((MAGIC*)sv)->mg_obj);
#endif

    char reflags[sizeof(INT_PAT_MODS) + MAX_CHARSET_NAME_LENGTH];

    /*
       we are in list context so stringify
       the modifiers that apply. We ignore "negative
       modifiers" in this scenario, and the default character set
    */

#if PERL_VERSION >= 14 || (PERL_VERSION == 13 && PERL_SUBVERSION >= 10)
    /* REGEX_DEPENDS_CHARSET is an enum, not a preprocessor feature macro.
     * Charset modifiers first appeared in 5.13.10 (stable 5.14). Omit /d:
     * the decoder compiles with zero flags, independently of caller hints. */
    if (get_regex_charset(RX_EXTFLAGS(re)) != REGEX_DEPENDS_CHARSET) {
        switch (get_regex_charset(RX_EXTFLAGS(re))) {
            case REGEX_LOCALE_CHARSET: reflags[left++] = 'l'; break;
            case REGEX_UNICODE_CHARSET: reflags[left++] = 'u'; break;
            case REGEX_ASCII_RESTRICTED_CHARSET: reflags[left++] = 'a'; break;
            case REGEX_ASCII_MORE_RESTRICTED_CHARSET:
                reflags[left++] = 'a'; reflags[left++] = 'a'; break;
            default: croak("Cannot serialize regexp with unknown character set");
        }
    }
#endif
    fptr = INT_PAT_MODS;
    match_flags = (U16)((RX_EXTFLAGS(re) & RXf_PMf_COMPILETIME)
                            >> RXf_PMf_STD_PMMOD_SHIFT);

    while((ch = *fptr++)) {
        if(match_flags & 1) {
            reflags[left++] = ch;
        }
        match_flags >>= 1;
    }

    srl_buf_cat_char(&enc->buf, SRL_HDR_REGEXP);
    srl_dump_pv(aTHX_ enc, RX_PRECOMP(re),RX_PRELEN(re), (RX_UTF8(re) ? SVf_UTF8 : 0));
    srl_dump_pv(aTHX_ enc, reflags, left, 0);
    return;
}

/* qr// has been an SVt_REGEXP on newer Perls and a magical scalar on
 * older ones. Require the real referent and the canonical class. */
SRL_STATIC_INLINE int
srl_is_canonical_regexp_object(pTHX_ SV *referent)
{
    HV *stash = SvSTASH(referent);
    const char *class_name = stash ? HvNAME_get(stash) : NULL;
    if (!class_name || HvNAMELEN_get(stash) != 6 ||
        !memEQ(class_name, "Regexp", 6))
        return 0;
#ifdef MODERN_REGEXP
    return SvTYPE(referent) == SVt_REGEXP;
#else
    return SvTYPE(referent) == SVt_PVMG &&
        mg_find(referent, PERL_MAGIC_qr) != NULL;
#endif
}

#define ASSUME_BYTES_PER_TAG 1
#define BUF_SIZE_ASSERT_CONTAINER(b, n, per_elem)                           \
    STMT_START {                                                            \
        const UV n_ = (UV)(n);                                              \
        const size_t overhead_ = (size_t)(2 + SRL_MAX_VARINT_LENGTH);       \
        const size_t max_n_ = (SRL_BUF_MAX_SIZE - overhead_) / (size_t)(per_elem); \
        if (expect_false(n_ > max_n_))                                      \
            croak("Sereal output buffer is too large");                     \
        BUF_SIZE_ASSERT((b), overhead_ + (size_t)(per_elem) * (size_t)n_);  \
    } STMT_END
#define BUF_SIZE_ASSERT_AV(b, n) BUF_SIZE_ASSERT_CONTAINER((b), (n), 1 * ASSUME_BYTES_PER_TAG)
#define BUF_SIZE_ASSERT_HV(b, n) BUF_SIZE_ASSERT_CONTAINER((b), (n), 2 * ASSUME_BYTES_PER_TAG)

static SRL_NOINLINE void
srl_dump_av(pTHX_ srl_encoder_t *enc, AV *src, U32 refcount)
{
    UV n;
    SV **svp;
    srl_encoder_frame frame;
    int magic = SvRMAGICAL(src) && (mg_find((SV *)src, PERL_MAGIC_tied)
                                    || mg_find((SV *)src, PERL_MAGIC_regdata));

    srl_frame_push(enc, &frame, (SV *)src);
    if (magic)
        srl_callback_begin(aTHX_ enc, NULL, NULL);
    n = av_len(src)+1;
    if (magic)
        srl_callback_end(aTHX_ enc);

    /* heuristic: n is virtually the min. size of any element */
    BUF_SIZE_ASSERT_AV(&enc->buf, n);

    if (n < 16 && refcount == 1 && !SRL_ENC_HAVE_OPTION(enc,SRL_F_CANONICAL_REFS)) {
        enc->buf.pos--; /* backup over previous REFN */
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_ARRAYREF + n);
    } else {
        /* header and num. elements */
        srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, SRL_HDR_ARRAY, n);
    }
    if (n) {
        UV i;
        if (magic) {
            for (i = 0; i < n; i++) {
                SV *value;
                srl_callback_begin(aTHX_ enc, NULL, NULL);
                svp = av_fetch(src, i, 0);
                srl_callback_end(aTHX_ enc);
                value = svp ? *svp : NULL;
                CALL_SRL_DUMP_SV(enc, value);
            }
        } else {
            svp = AvARRAY(src);
            for (i = 0; i < n; i++) {
                CALL_SRL_DUMP_SV(enc, svp[i]);
            }
        }
    }
    enc->frames = frame.parent;
}

/* Magical container APIs may enter Perl before returning their borrowed SV. */
SRL_STATIC_INLINE void
srl_hv_iterinit(pTHX_ srl_encoder_t *enc, HV *hash)
{
    int magic = SvMAGICAL(hash);
    if (magic) srl_callback_begin(aTHX_ enc, NULL, NULL);
    (void)hv_iterinit(hash);
    if (magic) srl_callback_end(aTHX_ enc);
}

SRL_STATIC_INLINE HE *
srl_hv_iternext(pTHX_ srl_encoder_t *enc, HV *hash)
{
    HE *entry;
    int magic = SvMAGICAL(hash);
    if (magic) srl_callback_begin(aTHX_ enc, NULL, NULL);
    entry = hv_iternext(hash);
    if (magic) srl_callback_end(aTHX_ enc);
    return entry;
}

SRL_STATIC_INLINE SV *
srl_hv_iterval(pTHX_ srl_encoder_t *enc, HV *hash, HE *entry)
{
    SV *value;
    int magic = SvMAGICAL(hash);
    if (magic) srl_callback_begin(aTHX_ enc, NULL, NULL);
    value = hv_iterval(hash, entry);
    if (magic) srl_callback_end(aTHX_ enc);
    return value;
}

static SRL_NOINLINE void
srl_dump_hv_unsorted_nomg(pTHX_ srl_encoder_t *enc, HV *src, UV n)
{
    HE *he = NULL;
    const int do_share_keys = HvSHAREKEYS((SV *)src);
    srl_encoder_frame frame;
    srl_frame_push(enc, &frame, (SV *)src);
    frame.cursor = &he;
    frame.sorted_base = 0;
    frame.sorted_count = 0;
    frame.sorted_keyed = 0;
    frame.active_sorted_key = NULL;
#ifdef XPERL_VERSION
    {
        UV i;
        const UV limit = HvENTRY_LIMIT(src);

        /* XPerl stores entries by position without bucket chains. */
        for (i = 0; i < limit && n; i++) {
            for (he = HvENTRY_FIRST(src, i); he;
                 he = HvENTRY_NEXT(src, he)) {
                SV *v = HeVAL(he);
                if (v != &PL_sv_placeholder) {
                    srl_dump_hk(aTHX_ enc, he, do_share_keys);
                    v = HeVAL(he);
                    CALL_SRL_DUMP_SV(enc, v);
                    if (--n == 0)
                        break;
                }
            }
        }
    }
#else
    {
        HE **he_ptr= HvARRAY(src);
        HE **he_end= he_ptr + HvMAX(src) + 1;

        do {
            for (he= *he_ptr++; he; he= HeNEXT(he) ) {
                SV *v= HeVAL(he);
                if (v != &PL_sv_placeholder) {
                    srl_dump_hk(aTHX_ enc, he, do_share_keys);
                    v = HeVAL(he);
                    CALL_SRL_DUMP_SV(enc, v);
                    if (--n == 0) {
                        he_ptr= he_end;
                        break;
                    }
                }
            }
        } while ( he_ptr < he_end );
    }
#endif
    if (n)
        croak("Sereal: input hash was modified during encoding");
    enc->frames = frame.parent;
}

/* Walking a hash with hv_iterinit()/hv_iternext() resets the iterator that
 * a caller's each() relies on. For hashes that keep their iterator in the
 * HV (i.e. not tied ones), save it before such a walk and restore it after. */
typedef struct {
    I32 riter;
    HE *eiter;
    int lazydel;
} srl_hv_iter_state_t;

SRL_STATIC_INLINE void
srl_hv_iter_save(pTHX_ HV *hv, srl_hv_iter_state_t *st)
{
    st->riter = HvRITER_get(hv);
    st->eiter = HvEITER_get(hv);
    /* When the caller deleted its current each() entry, perl unlinks the HE
     * but defers freeing it (HvLAZYDEL) until the iterator moves on;
     * hv_iterinit() would free it now, while the caller still owns it. Hide
     * the flag across the walk and restore it together with the entry. */
    st->lazydel = HvLAZYDEL(hv) ? 1 : 0;
    HvLAZYDEL_off(hv);
}

SRL_STATIC_INLINE void
srl_hv_iter_restore(pTHX_ HV *hv, const srl_hv_iter_state_t *st)
{
    HE *eiter = st->eiter;
    if (eiter && !st->lazydel) {
        /* A callback that ran during the walk (FETCH, FREEZE, DESTROY, ...) may
         * have deleted or moved the caller's current entry. While the walk owns
         * HvEITER, perl frees a deleted entry immediately instead of deferring
         * it, so only restore the pointer if it is still linked where it was. */
        HE *he = NULL;
#ifdef XPERL_VERSION
        if (HvARRAY(hv) && HvHasAUX(hv) && st->riter >= 0) {
            UV i;
            const UV limit = HvENTRY_LIMIT(hv);
            for (i = 0; i < limit && !he; i++) {
                for (he = HvENTRY_FIRST(hv, i); he;
                     he = HvENTRY_NEXT(hv, he))
                    if (he == eiter) break;
            }
        }
#else
        /* SvOOK: belt and braces, the walk's hv_iternext() re-creates the aux. */
        if (HvARRAY(hv) && SvOOK((SV *)hv) && st->riter >= 0) {
            /* Under PERL_HASH_RANDOMIZE_KEYS, RITER is a position in
             * iteration order, not a bucket number: the bucket is
             * (riter ^ xhv_rand) & HvMAX, as PERL_HASH_ITER_BUCKET()
             * computes it. If xhv_rand changed during the walk (a split),
             * the lookup legitimately fails and EITER is dropped; perl
             * already documents iteration after insertion as undefined.
             * RITER >= 0 implies the HV has its aux struct. */
#ifdef PERL_HASH_RANDOMIZE_KEYS
            const STRLEN bucket = ((STRLEN)st->riter ^ (STRLEN)HvAUX(hv)->xhv_rand) & HvMAX(hv);
#else
            const STRLEN bucket = (STRLEN)st->riter;
#endif
            if (bucket <= HvMAX(hv))
                for (he = HvARRAY(hv)[bucket]; he; he = HeNEXT(he))
                    if (he == eiter) break;
        }
#endif
        if (!he) eiter = NULL;
    }
    /* A lazily-deleted entry is already unlinked and owned by the iterator
     * alone; with the flag off nothing freed it during the walk. */
    HvRITER_set(hv, st->riter);
    HvEITER_set(hv, eiter);
    if (st->lazydel && eiter)
        HvLAZYDEL_on(hv);
}

static SRL_NOINLINE void
srl_dump_hv_unsorted_mg(pTHX_ srl_encoder_t *enc, HV *src, const UV n)
{
    HE *he = NULL;
    UV i= 0;
    const int do_share_keys = HvSHAREKEYS((SV *)src);
    /* Tied hashes keep their iterator in Perl (FIRSTKEY/NEXTKEY). */
    const int keep_iter = !mg_find((SV *)src, PERL_MAGIC_tied);
    srl_hv_iter_state_t iter_state;
    srl_encoder_frame frame;
    srl_frame_push(enc, &frame, (SV *)src);
    frame.cursor = &he;
    frame.sorted_base = 0;
    frame.sorted_count = 0;
    frame.sorted_keyed = 0;
    frame.active_sorted_key = NULL;

    if (keep_iter)
        srl_hv_iter_save(aTHX_ src, &iter_state);
    srl_hv_iterinit(aTHX_ enc, src); /* return value not reliable according to API docs */
    while ((he = srl_hv_iternext(aTHX_ enc, src))) {
        SV *v;
        if (expect_false( i == n ))
            croak("Panic: cannot serialize a tied hash which changes its size!");
        srl_dump_hk(aTHX_ enc, he, do_share_keys);
        v= srl_hv_iterval(aTHX_ enc, src, he);
        CALL_SRL_DUMP_SV(enc, v);
        ++i;
    }
    if (expect_false( i != n ))
        croak("Panic: cannot serialize a tied hash which changes its size!");
    if (keep_iter)
        srl_hv_iter_restore(aTHX_ src, &iter_state);
    enc->frames = frame.parent;
}

/* sorting hashes - nothing in perl is easy. ever.
 *
 * Some things to keep in mind about perl hashes as you read this code:
 *
 * Hashes may be shared or not. Usually shared. This means they share their
 * key data via PL_strtab.
 *
 * Hashes may be tied or not. Usually not. When tied the keys from the hash
 * are available only as SV *'s, and when untied, the keys from the hash are
 * accessed via HE *'s.
 *
 * Some HE's actually contains SV's but most contain a ptr/len combo with
 * an utf8 flag. To make things even more interesting utf8 keys are
 * normalized to latin1 by perl where possible before being stored in the HE,
 * with the utf8 flag indicating "was utf8" instead of "is utf8" or "not utf8".
 *
 * The complexity about accessing the key for a hash can be managed away by
 * perl via API's like hv_iterkeysv(), but using that means constructing mortal
 * SV's for each key as we go.
 *
 * We could in theory use the HePV() interface, but one annoying result of the
 * "was utf8" logic is that we can't use a sort comparator which looks
 * at the raw binary of the keys when the keys might contain utf8. A utf8 key
 * like "\xDF" will be downgraded to ascii in the HE form, but will be upgraded
 * to the utf8 representation in the SV form. So if we want to do "fast" sorting
 * we have to restrict it to non-utf8/non-sv keys, and force the use of the SV
 * based API (which we have to use for tie's anyway) when we see a UTF8 key.
 *
 * Which is what we do below. In order to sort a hash we need to construct an
 * array of its contents, in srl_dump_sorted_nomg() we walk the hash, checking
 * each key, and copying each HE over into a scratch buffer which it then sorts.
 * If during the transcription process it sees any utf8 or SV keys it exits
 * immediately, and falls through to srl_dump_sort_mg(), which uses hv_iterkeysv()
 * to construct an array of HE_SV instead, which we then sort.
 */



SRL_STATIC_INLINE int
he_islt(const HE *a, const HE *b)
{
    /* no need for a dTHX here, we don't use anything that needs it */
    const STRLEN la = HeKLEN(a);
    const STRLEN lb = HeKLEN(b);
    const int cmp = memcmp(HeKEY(a), HeKEY(b), la < lb ? la : lb);
    if (cmp) {
        return cmp < 0;
    } else {
        return la < lb;
    }
}

SRL_STATIC_INLINE int
he_sv_islt_fast(const HE_SV *a, const HE_SV *b)
{
    /* no need for a dTHX here, we don't use anything that needs it */
    const char *a_ptr;
    const char *b_ptr;
    int a_isutf8;
    int b_isutf8;
    STRLEN a_len;
    STRLEN b_len;
    if (expect_true(!a->key.sv && !b->key.sv)) {
        HEK * const ah = HeKEY_hek(a->val.he);
        HEK * const bh = HeKEY_hek(b->val.he);
        const STRLEN la = HEK_LEN(ah);
        const STRLEN lb = HEK_LEN(bh);
        int cmp;
        if (la != lb)
            return la < lb;
        cmp = (HEK_UTF8(ah) ? 0 : 1) - (HEK_UTF8(bh) ? 0 : 1);
        if (cmp)
            return cmp < 0;
        return memcmp(HEK_KEY(ah), HEK_KEY(bh), la) < 0;
    }
    a_len = a->key.sv ? SvCUR(a->key.sv) : HeKLEN(a->val.he);
    b_len = b->key.sv ? SvCUR(b->key.sv) : HeKLEN(b->val.he);
    if (a_len != b_len) {
        return a_len < b_len;
    }
    a_isutf8 = (a->key.sv ? SvUTF8(a->key.sv) : HeKUTF8(a->val.he)) ? 0 : 1;
    b_isutf8 = (b->key.sv ? SvUTF8(b->key.sv) : HeKUTF8(b->val.he)) ? 0 : 1;
    if (a_isutf8 != b_isutf8) {
        return a_isutf8 < b_isutf8;
    }
    a_ptr = a->key.sv ? SvPVX_const(a->key.sv) : HeKEY(a->val.he);
    b_ptr = b->key.sv ? SvPVX_const(b->key.sv) : HeKEY(b->val.he);
    return memcmp(a_ptr, b_ptr, a_len) < 0;
}

#define ISLT_HE_SV(a,b)    he_sv_islt_fast( a, b )
#define ISLT_SV_CMP(a,b)   sv_cmp(a->key.sv, b->key.sv) == sort_dir


static SRL_NOINLINE void
srl_qsort_perl(pTHX_ const int sort_dir, const UV n, HE_SV *array)
{
    /* hack to forcefully disable "use bytes" */
    COP cop= *PL_curcop;
    cop.op_private= 0;

    ENTER;
    SAVETMPS;

    SAVEVPTR (PL_curcop);
    PL_curcop= &cop;

    /* now sort */
    QSORT(HE_SV, array, n, ISLT_SV_CMP);

    FREETMPS;
    LEAVE;
}

static SRL_NOINLINE void
srl_qsort_he_sv(const UV n, HE_SV *array)
{
    QSORT(HE_SV, array, n, ISLT_HE_SV);
}

SRL_STATIC_INLINE void
srl_qsort(pTHX_ srl_encoder_t *enc, const UV n, HE_SV *array)
{
    if (n <= 1)
        return;
    if ( SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS_PERL) ) {
        const int sort_dir= SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS_PERL_REV) ? 1 : -1;
        srl_qsort_perl(aTHX_ sort_dir, n, array);
    } else if (n <= 12) {
        UV i;
        for (i = 1; i < n; i++) {
            HE_SV cur = array[i];
            UV j = i;
            while (j > 0 && he_sv_islt_fast(&cur, &array[j - 1])) {
                array[j] = array[j - 1];
                j--;
            }
            array[j] = cur;
        }
    } else {
        srl_qsort_he_sv(n, array);
    }
}

/* Forward declarations so sort helpers can share key-dumping logic cleanly. */
SRL_STATIC_INLINE int srl_try_dump_shared_he_key(pTHX_ srl_encoder_t *enc, HE *src, const int share_keys);
SRL_STATIC_INLINE void srl_dump_hk_pv(pTHX_ srl_encoder_t *enc, const char *str, STRLEN len, int is_utf8);

SRL_STATIC_INLINE size_t
srl_sort_buf_alloc(pTHX_ srl_encoder_t *enc, UV n)
{
    const size_t base = enc->sort_buf_used;
    const size_t max_items = (size_t)~(size_t)0 / sizeof(HE_SV);
    size_t needed;
    if (expect_false(n > (UV)max_items || (size_t)n > max_items - base))
        croak("Sereal sort buffer size overflow");
    needed = base + (size_t)n;
    if (expect_false(needed > enc->sort_buf_cap)) {
        size_t new_cap = enc->sort_buf_cap ? enc->sort_buf_cap : 32;
        HE_SV *new_buf;
        while (new_cap < needed) {
            if (new_cap > max_items / 2) {
                new_cap = needed;
                break;
            }
            new_cap *= 2;
        }
        if (enc->sort_buf) {
            new_buf = enc->sort_buf;
            Renew(new_buf, new_cap, HE_SV);
        } else {
            Newx(new_buf, new_cap, HE_SV);
        }
        if (expect_false(!new_buf)) {
            enc->sort_buf_used = 0;
            croak("Out of memory");
        }
        enc->sort_buf = new_buf;
        enc->sort_buf_cap = new_cap;
    }
    enc->sort_buf_used = needed;
    return base;
}

SRL_STATIC_INLINE SV *
srl_clone_hv_key_pv(pTHX_ srl_encoder_t *enc, SV *key,
                    const size_t sorted_base, const UV sorted_count, const int is_tie)
{
    if (SvMAGICAL(key) || SvROK(key) || !SvOK(key)) {
        SV * const copy = sv_2mortal(newSV(0));
        if (!is_tie) {
            enc->frames->sorted_base = sorted_base;
            enc->frames->sorted_count = sorted_count;
        }
        srl_callback_begin(aTHX_ enc, key, NULL);
        sv_copypv(copy, key);
        srl_callback_end(aTHX_ enc);
        return copy;
    }
    if (!SvPOK(key)) {
        SV * const copy = sv_2mortal(newSV(0));
        sv_copypv(copy, key);
        return copy;
    }
    return sv_2mortal(newSVsv_flags(key, 0));
}

static SRL_NOINLINE void
srl_collect_hv_sv_tied(pTHX_ srl_encoder_t *enc, HV *src, const UV n, const size_t base)
{
    HE *he = NULL;
    UV i = 0;
    /* Tied hashes keep their iterator in Perl (FIRSTKEY/NEXTKEY). */
    const int keep_iter = !mg_find((SV *)src, PERL_MAGIC_tied);
    srl_hv_iter_state_t iter_state;
    HE_SV * const array = enc->sort_buf + base;

    enc->frames->cursor = &he;
    if (keep_iter)
        srl_hv_iter_save(aTHX_ src, &iter_state);
    srl_hv_iterinit(aTHX_ enc, src); /* return value not reliable according to API docs */
    while ((he = srl_hv_iternext(aTHX_ enc, src))) {
        SV *key;
        srl_callback_begin(aTHX_ enc, NULL, NULL);
        key = hv_iterkeysv(he);
        srl_callback_end(aTHX_ enc);
        if (expect_false( i == n ))
            croak("Panic: cannot serialize a %s hash which changes its size!", "tied");
        array[i].key.sv = srl_clone_hv_key_pv(aTHX_ enc, key, 0, 0, 1);
        array[i].val.he = NULL;
        i++;
    }
    if (expect_false( i != n ))
        croak("Panic: can not serialize a %s hash which changes it size!", "tied");
    if (keep_iter)
        srl_hv_iter_restore(aTHX_ src, &iter_state);
    enc->frames->cursor = NULL;
}

static SRL_NOINLINE void
srl_dump_hv_sv(pTHX_ srl_encoder_t *enc, HV *src, const UV n)
{
    HE *he = NULL;
    const int is_tie= SvMAGICAL(src);
    srl_encoder_frame frame;
    const size_t base = srl_sort_buf_alloc(aTHX_ enc, n);
    HE_SV * const array = enc->sort_buf + base;

    /* This sub is used for ties, hashes with SV keys, and SORT_KEYS_PERL.
     * Only keys are collected for sorting; values are fetched at use when
     * magical or after callbacks run. */

    srl_frame_push(enc, &frame, (SV *)src);
    frame.cursor = &he;
    frame.sorted_base = 0;
    frame.sorted_count = 0;
    frame.sorted_keyed = 0;
    frame.active_sorted_key = NULL;

    if (is_tie) {
        srl_collect_hv_sv_tied(aTHX_ enc, src, n, base);
        frame.cursor = &he;
    } else {
        /* Untied, non-magical hash: walk HvARRAY directly so Perl's each()
         * iterator state is never disturbed and shared/COW mortal keys avoid an extra copy. */
        UV i = 0;
#ifdef XPERL_VERSION
        UV bi;
        const UV limit = HvENTRY_LIMIT(src);
        for (bi = 0; bi < limit; bi++) {
            for (he = HvENTRY_FIRST(src, bi); he; he = HvENTRY_NEXT(src, he)) {
#else
        HE **he_ptr = HvARRAY(src);
        HE ** const he_end = he_ptr + HvMAX(src) + 1;
        do {
            for (he = *he_ptr++; he; he = HeNEXT(he)) {
#endif
                SV *key;
                if (HeVAL(he) == &PL_sv_placeholder)
                    continue;
                if (expect_false( i == n ))
                    croak("Panic: cannot serialize a %s hash which changes its size!", "untied");
                if (expect_false( HeKLEN(he) == HEf_SVKEY )) {
                    key = HeSVKEY(he);
                    if (expect_false(!key))
                        croak("Panic: unexpected NULL SVKEY in hash");
                    array[i].key.sv = srl_clone_hv_key_pv(aTHX_ enc, key, base, i, 0);
                } else {
                    /* hv_iterkeysv returns a shared-hash COW mortal SV on Perl 5.10+. */
                    array[i].key.sv = hv_iterkeysv(he);
                }
                if (expect_false(frame.sorted_keyed))
                    srl_callback_hold(aTHX_ enc, array[i].key.sv);
                array[i].val.he = he;
                i++;
            }
#ifndef XPERL_VERSION
        } while (he_ptr < he_end);
#else
        }
#endif
        if (expect_false( i != n ))
            croak("Panic: can not serialize a %s hash which changes it size!", "untied");
        frame.sorted_base = base;
        frame.sorted_count = n;
    }

    he = NULL;
    if (SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS))
        srl_qsort(aTHX_ enc, n, array);

    {
        UV k;
        for (k = 0; k < n; k++) {
            /* Nested sorted hashes may Renew enc->sort_buf; index every iteration
             * and never read item after CALL_SRL_DUMP_SV. */
            HE_SV * const item = &enc->sort_buf[base + k];
            SV *value;
            frame.active_sorted_key = (!is_tie && frame.sorted_keyed) ? item->key.sv : NULL;
            if (is_tie || frame.sorted_keyed) {
                if (is_tie) srl_callback_begin(aTHX_ enc, NULL, NULL);
                he = hv_fetch_ent(src, item->key.sv, 0, 0);
                if (is_tie) srl_callback_end(aTHX_ enc);
                if (!he || (!is_tie && he != item->val.he))
                    croak("Sereal: input hash was modified during encoding");
                value = HeVAL(he);
            } else {
                he = item->val.he;
                value = HeVAL(he);
            }
            srl_dump_hk_sv(aTHX_ enc, item->key.sv);
            CALL_SRL_DUMP_SV(enc, value);
            if (!is_tie) {
                frame.sorted_base = base + k + 1;
                --frame.sorted_count;
            }
        }
    }
    enc->sort_buf_used = base;
    enc->frames = frame.parent;
}


static SRL_NOINLINE void
srl_dump_hv_sorted_nomg(pTHX_ srl_encoder_t *enc, HV *src, const UV n)
{
    HE *he = NULL;
    const int do_share_keys = HvSHAREKEYS((SV *)src);
    srl_encoder_frame frame;
    const size_t base = srl_sort_buf_alloc(aTHX_ enc, n);
    HE_SV * const array = enc->sort_buf + base;
    HE_SV *array_ptr = array;
    HE_SV * const array_end = array + n;

    srl_frame_push(enc, &frame, (SV *)src);
    frame.cursor = &he;
    frame.sorted_base = 0;
    frame.sorted_count = 0;
    frame.sorted_keyed = 0;
    frame.active_sorted_key = NULL;

    /* This sub is used only for untied hashes and when the user wants
     * sorted keys, but not necessarily the order that perl would use. */
    {
#ifdef XPERL_VERSION
        UV bi;
        const UV limit = HvENTRY_LIMIT(src);
        for (bi = 0; bi < limit; bi++) {
            for (he = HvENTRY_FIRST(src, bi); he; he = HvENTRY_NEXT(src, he)) {
#else
        HE **he_ptr = HvARRAY(src);
        HE ** const he_end = he_ptr + HvMAX(src) + 1;
        do {
            for (he = *he_ptr++; he; he = HeNEXT(he)) {
#endif
                if (HeVAL(he) == &PL_sv_placeholder)
                    continue;
                if (expect_false( HeKLEN(he) == HEf_SVKEY )) {
                    enc->frames = frame.parent;
                    enc->sort_buf_used = base;
                    srl_dump_hv_sv(aTHX_ enc, src, n);
                    return;
                }
                if (expect_false( array_ptr == array_end ))
                    croak("Panic: cannot serialize an untied hash which changes its size!");
                if ( HeKWASUTF8(he) ) {
                    array_ptr->key.sv = hv_iterkeysv(he);
                } else {
                    array_ptr->key.sv = NULL;
                }
                array_ptr->val.he = he;
                array_ptr++;
            }
#ifndef XPERL_VERSION
        } while (he_ptr < he_end);
#else
        }
#endif
    }
    if (expect_false( array_ptr != array_end ))
        croak("Panic: cannot serialize an untied hash which changes its size!");

    he = NULL;
    frame.sorted_base = base;
    frame.sorted_count = n;
    srl_qsort(aTHX_ enc, n, array);

    {
        UV k;
        for (k = 0; k < n; k++) {
            /* Nested sorted hashes may Renew enc->sort_buf; index every iteration
             * and never read item after CALL_SRL_DUMP_SV. */
            HE_SV * const item = &enc->sort_buf[base + k];
            SV *v;
            /* A previous callback retained the future keys. Reuse that
             * stable key for validation of this entry's callbacks. */
            frame.active_sorted_key = frame.sorted_keyed ? item->key.sv : NULL;
            if (frame.sorted_keyed) {
                he = hv_fetch_ent(src, item->key.sv, 0, 0);
                if (!he || he != item->val.he)
                    croak("Sereal: input hash was modified during encoding");
            } else {
                he = item->val.he;
            }
            if (!frame.sorted_keyed && item->key.sv != NULL) {
                /* HeKWASUTF8 key was already upgraded to UTF-8 for sorting. */
                if (!srl_try_dump_shared_he_key(aTHX_ enc, he, do_share_keys))
                    srl_dump_hk_pv(aTHX_ enc, SvPVX_const(item->key.sv), SvCUR(item->key.sv), 1);
            } else {
                srl_dump_hk(aTHX_ enc, he, do_share_keys);
            }
            v = HeVAL(he);
            CALL_SRL_DUMP_SV(enc, v);
            frame.sorted_base = base + k + 1;
            --frame.sorted_count;
        }
    }
    enc->sort_buf_used = base;
    enc->frames = frame.parent;
}

static SRL_NOINLINE UV
srl_count_tied_hv(pTHX_ srl_encoder_t *enc, HV *src)
{
    HE *he = NULL;
    UV n = 0;
    srl_encoder_frame frame;
    srl_frame_push(enc, &frame, (SV *)src);
    frame.cursor = &he;
    frame.sorted_base = 0;
    frame.sorted_count = 0;
    frame.sorted_keyed = 0;
    frame.active_sorted_key = NULL;
    /* for tied hashes, we have to iterate to find the number of entries. Alas... */
    srl_hv_iterinit(aTHX_ enc, src); /* return value not reliable according to API docs */
    while ((he = srl_hv_iternext(aTHX_ enc, src))) { ++n; }
    enc->frames = frame.parent;
    return n;
}

static SRL_NOINLINE void
srl_dump_hv(pTHX_ srl_encoder_t *enc, HV *src, U32 refcount)
{
    UV n;
    if ( expect_false(SvMAGICAL(src) && mg_find((SV *)src, PERL_MAGIC_tied)) ) {
        n = srl_count_tied_hv(aTHX_ enc, src);
    }
    else {
        n = HvUSEDKEYS(src);
    }

    BUF_SIZE_ASSERT_HV(&enc->buf, n);
    if (n < 16 && refcount == 1 && !SRL_ENC_HAVE_OPTION(enc,SRL_F_CANONICAL_REFS)) {
        enc->buf.pos--; /* backup over the previous REFN */
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_HASHREF + n);
    } else {
        srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, SRL_HDR_HASH, n);
    }

    if ( n ) {
        if ( SvMAGICAL(src) || SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS_PERL) ) {
            /* SORT_KEYS_PERL implies SORT_KEYS, but we check for either just to be
             * careful - yves*/
            if ( SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS|SRL_F_SORT_KEYS_PERL) ) {
                srl_dump_hv_sv(aTHX_ enc, src, n);
                return;
            }
            srl_dump_hv_unsorted_mg(aTHX_ enc, src, n);
            return;
        }
        if ( SRL_ENC_HAVE_OPTION(enc, SRL_F_SORT_KEYS) ) {
            srl_dump_hv_sorted_nomg(aTHX_ enc, src, n);
            return;
        }
        srl_dump_hv_unsorted_nomg(aTHX_ enc, src, n);
        return;
    }
}



/* Shared key strings are immutable, so their pointers can identify COPY
 * targets. This table is separate from scalar-value alias deduplication. */
SRL_STATIC_INLINE int
srl_dump_shared_hk(pTHX_ srl_encoder_t *enc, HEK *hek)
{
    PTABLE_t *seen = SRL_GET_STR_PTR_SEENHASH(enc);
    const ptrdiff_t offset = (ptrdiff_t)PTABLE_fetch(seen, hek);
    if (HEK_FLAGS(hek) & SRL_HVhek_NOTSHARED)
        return 0;
    if (offset) {
        srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_COPY, (UV)offset);
        return 1;
    }
    PTABLE_store(seen, hek, INT2PTR(void *, BODY_POS_OFS(&enc->buf)));
    if (SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS))
        srl_callback_hold_key(aTHX_ enc, hek);
    return 0;
}

SRL_STATIC_INLINE void
srl_dump_hk_pv(pTHX_ srl_encoder_t *enc, const char *str, STRLEN len, int is_utf8)
{
    /* Keys share literal definitions with values, but never enter alias_ofs.
     * Keep only literal COPY targets. */
    if (SRL_ENC_HAVE_OPTION(enc, SRL_F_DEDUPE_STRINGS)
        && SRL_ENC_HAVE_OPTION(enc, SRL_F_SHARED_HASHKEYS))
    {
        int found;
        srl_str_dedupe_slot_t *slot = srl_str_dedupe_lookup_or_insert(
            aTHX_ &enc->str_dedupe_tbl, &enc->buf,
            str, len, (U32)(is_utf8 ? 1U : 0U),
            (UV)BODY_POS_OFS(&enc->buf), &found
        );
        if (found) {
            srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_COPY, slot->copy_ofs);
            return;
        }
    }
    srl_dump_pv(aTHX_ enc, str, len, is_utf8);
}

SRL_STATIC_INLINE void
srl_dump_hk_sv(pTHX_ srl_encoder_t *enc, SV *src)
{
    STRLEN len;
    const char *str = SvPV(src, len);
    if (!SRL_ENC_HAVE_OPTION(enc, SRL_F_DEDUPE_STRINGS)
        && SvIsCOW_shared_hash(src)
        && SRL_ENC_HAVE_OPTION(enc, SRL_F_SHARED_HASHKEYS)
        && srl_dump_shared_hk(aTHX_ enc, SvSHARED_HEK_FROM_PV(SvPVX(src))))
        return;

    srl_dump_hk_pv(aTHX_ enc, str, len, SvUTF8(src));
}

SRL_STATIC_INLINE int
srl_try_dump_shared_he_key(pTHX_ srl_encoder_t *enc, HE *src, const int share_keys)
{
    /* This logic is an optimization for output space: We keep track of
     * all seen hash key strings that are in perl's shared string storage.
     * If we see one again, we just emit a COPY instruction.
     * This means that we only need to keep a ptr table since the strings
     * don't move in the shared key storage -- otherwise, we'd have to
     * compare strings / keep a full string hash table. */
    if ( share_keys && SRL_ENC_HAVE_OPTION(enc, SRL_F_SHARED_HASHKEYS)
         && !SRL_ENC_HAVE_OPTION(enc, SRL_F_DEDUPE_STRINGS)
#if PERL_VERSION >= 10
         && (!DO_SHARED_HASH_ENTRY_REFCOUNT_CHECK
            || src->he_valu.hent_refcount > 1)
#endif
        )
    {
        return srl_dump_shared_hk(aTHX_ enc, HeKEY_hek(src));
    }
    return 0;
}

SRL_STATIC_INLINE void
srl_dump_hk(pTHX_ srl_encoder_t *enc, HE *src, const int share_keys)
{
    char *str;
    STRLEN len;
    char mode;

    if (HeKLEN(src) == HEf_SVKEY) {
        SV *sv = HeSVKEY(src);

        srl_getmagic(aTHX_ enc, sv, NULL);
        str = SvPV_nomg(sv, len);
        mode= SvUTF8(sv) ? 1 : 0;

    }
    else {
        str = HeKEY(src);
        if (srl_try_dump_shared_he_key(aTHX_ enc, src, share_keys))
            return;
        len= HeKLEN(src);
        mode= HeKWASUTF8(src) ? 2 :  HeKUTF8(src) ? 1 : 0;
    }
    if (mode == 2) { /* must convert back to utf8 */
        char* utf8= (char *)Perl_bytes_to_utf8(aTHX_ (U8 *)str, &len);
        srl_dump_hk_pv(aTHX_ enc, utf8, len, 1);
        Safefree(utf8);
    } else {
        srl_dump_hk_pv(aTHX_ enc, str, len, mode);
    }
}

static SRL_NOINLINE void
srl_dump_svpv_dedupe(pTHX_ srl_encoder_t *enc, const char *str, STRLEN len, int is_utf8, int allow_alias)
{
    int found;
    UV current_ofs = (UV)BODY_POS_OFS(&enc->buf);
    srl_str_dedupe_slot_t *slot = srl_str_dedupe_lookup_or_insert(
        aTHX_ &enc->str_dedupe_tbl, &enc->buf,
        str, len, (U32)(is_utf8 ? 1U : 0U), current_ofs, &found
    );
    if (found) {
        if (SRL_ENC_HAVE_OPTION(enc, SRL_F_ALIASED_DEDUPE_STRINGS)) {
            /* REFN needs a new referent, not a container-slot ALIAS. Leave
             * its scalar in ref_seenhash and use COPY for repeated text. */
            if (slot->alias_ofs != 0 && allow_alias) {
                SRL_SET_TRACK_FLAG(*(enc->buf.body_pos + slot->alias_ofs));
                srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_ALIAS, slot->alias_ofs);
                return;
            }
            /* This value will be emitted as COPY of a prior literal (e.g. a
             * hash key). Record its offset so later values may ALIAS it. */
            if (slot->alias_ofs == 0)
                slot->alias_ofs = current_ofs;
        }
        srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_COPY, slot->copy_ofs);
        return;
    }
    if (SRL_ENC_HAVE_OPTION(enc, SRL_F_ALIASED_DEDUPE_STRINGS))
        slot->alias_ofs = current_ofs;
    srl_dump_pv(aTHX_ enc, str, len, is_utf8);
}

SRL_STATIC_INLINE void
srl_dump_svpv_pv(pTHX_ srl_encoder_t *enc, SV *src, const char *str, STRLEN len, int allow_alias)
{
    int is_utf8 = SvUTF8(src) ? 1 : 0;
    if (expect_false( SRL_ENC_HAVE_OPTION(enc, SRL_F_DEDUPE_STRINGS) && len > 3 )) {
        srl_dump_svpv_dedupe(aTHX_ enc, str, len, is_utf8, allow_alias);
        return;
    }
    srl_dump_pv(aTHX_ enc, str, len, is_utf8);
}

SRL_STATIC_INLINE void
srl_dump_svpv(pTHX_ srl_encoder_t *enc, SV *src, int allow_alias)
{
    STRLEN len;
    const char *str = SvPV_nomg(src, len);
    srl_dump_svpv_pv(aTHX_ enc, src, str, len, allow_alias);
}

SRL_STATIC_INLINE void
srl_dump_pv(pTHX_ srl_encoder_t *enc, const char* src, STRLEN src_len, int is_utf8)
{
    if (expect_false((size_t)src_len > SRL_BUF_MAX_SIZE - (size_t)(1 + SRL_MAX_VARINT_LENGTH)))
        croak("Sereal output buffer is too large");
    BUF_SIZE_ASSERT(&enc->buf, 1 + SRL_MAX_VARINT_LENGTH + src_len); /* overallocate a bit sometimes */
    if (is_utf8) {
        srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, SRL_HDR_STR_UTF8, src_len);
    } else if (src_len <= SRL_MASK_SHORT_BINARY_LEN) {
        srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_SHORT_BINARY_LOW | (char)src_len);
    } else {
        srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, SRL_HDR_BINARY, src_len);
    }
    if (src_len) {
        Copy(src, enc->buf.pos, src_len, char);
        enc->buf.pos += src_len;
    }
}

static SRL_NOINLINE void
srl_dump_vstring(pTHX_ srl_encoder_t *enc, SV *src, int allow_alias)
{
    STRLEN len;
    const char *spelling;
    const U8 ext_tag = SvUTF8(src) ? SRL_EXT_VSTRING_UTF8 : SRL_EXT_VSTRING_BINARY;
#ifdef SvVSTRING
    spelling = SvVSTRING(src, len);
#else
    {
        MAGIC *vstring_mg = SvVSTRING_mg(src);
        if (!vstring_mg || !vstring_mg->mg_ptr || vstring_mg->mg_len < 0) {
            srl_dump_svpv(aTHX_ enc, src, allow_alias);
            return;
        }
        spelling = vstring_mg->mg_ptr;
        len = (STRLEN)vstring_mg->mg_len;
    }
#endif
    if (!spelling) {
        srl_dump_svpv(aTHX_ enc, src, allow_alias);
        return;
    }
    if (len >= I32_MAX) {
        srl_dump_svpv(aTHX_ enc, src, allow_alias);
        return;
    }
    {
        SV *roundtrip = sv_2mortal(newSV(0));
        const char *spelling_end = spelling + len;
        const char *parsed;
        STRLEN src_len, roundtrip_len;
        const char *src_pv;
        const char *roundtrip_pv;
        (void)sv_grow(roundtrip, len + 1);
        parsed = scan_vstring(spelling, spelling_end, roundtrip);
        if (parsed != spelling_end) {
            srl_dump_svpv(aTHX_ enc, src, allow_alias);
            return;
        }
        src_pv = SvPV_nomg(src, src_len);
        roundtrip_pv = SvPV(roundtrip, roundtrip_len);
        if (src_len != roundtrip_len
            || !!SvUTF8(src) != !!SvUTF8(roundtrip)
            || memNE(src_pv, roundtrip_pv, src_len))
        {
            /* The magic spelling and PV can diverge after mutation. In that
             * case preserve the actual scalar value as an ordinary string. */
            srl_dump_svpv(aTHX_ enc, src, allow_alias);
            return;
        }
    }
    BUF_SIZE_ASSERT(&enc->buf, 2 + SRL_MAX_VARINT_LENGTH + len);
    srl_buf_cat_char_nocheck(&enc->buf, SRL_HDR_EXTEND);
    srl_buf_cat_char_nocheck(&enc->buf, ext_tag);
    srl_buf_cat_varint_nocheck(aTHX_ &enc->buf, 0, len);
    Copy(spelling, enc->buf.pos, len, char);
    enc->buf.pos += len;
}

#ifdef HAS_HV_BACKREFS
AV *
srl_hv_backreferences_p_safe(pTHX_ HV *hv) {
    if (SvOOK(hv)) {
        struct xpvhv_aux * const iter = HvAUX(hv);
        return iter->xhv_backreferences;
    } else {
        return NULL;
    }
}
#endif

/* Build diagnostics from the referent's type and stash, never from overloaded
 * stringification. Keep the class name's UTF-8 flag for warn/croak. */
SRL_STATIC_INLINE SV *
srl_unsupported_type_name(pTHX_ SV *src)
{
    SV *name = sv_2mortal(newSVpvs(""));
    if (SvOBJECT(src)) {
        sv_setpv(name, sv_reftype(src, 1));
#if PERL_VERSION >= 16
        if (HvNAMEUTF8(SvSTASH(src)))
            SvUTF8_on(name);
#endif
        sv_catpvs(name, "=");
    }
    sv_catpv(name, sv_reftype(src, 0));
    return name;
}

static SRL_NOINLINE void
srl_handle_unsupported_svtype(pTHX_ srl_encoder_t *enc, SV *src, svtype svt, SV *refsv, SSize_t ref_rewrite_pos, UV weak_rewrite_ofs)
{
    if ( SRL_ENC_HAVE_OPTION(enc, SRL_F_UNDEF_UNKNOWN) ) {
        if (SRL_ENC_HAVE_OPTION(enc, SRL_F_WARN_UNKNOWN)) {
            srl_callback_begin(aTHX_ enc, src, refsv);
            warn("Found type %u %"SVf"(0x%p), but it is not representable "
                 "by the Sereal encoding format; will encode as an "
                 "undefined value", (svt), SVfARG(srl_unsupported_type_name(aTHX_ src)), (src));
            srl_callback_end(aTHX_ enc);
        }
        if (ref_rewrite_pos) {
            /* make sure we don't keep a reference to the thing that we do not
             * want to serialize around for REFP and ALIAS output */
            PTABLE_t *ref_seenhash= SRL_GET_REF_SEENHASH(enc);
            PTABLE_delete(ref_seenhash, src);
            if (weak_rewrite_ofs) {
                srl_buffer_char *weak_pos= enc->buf.body_pos + weak_rewrite_ofs;
                *weak_pos= (srl_buffer_char)((*weak_pos & SRL_HDR_TRACK_FLAG) |
                                             SRL_HDR_PAD);
                PTABLE_delete(SRL_GET_WEAK_SEENHASH(enc), src);
            }
            enc->buf.pos= enc->buf.body_pos + ref_rewrite_pos;
        }
        srl_buf_cat_char(&enc->buf, SRL_HDR_UNDEF);
    }
    else if ( SRL_ENC_HAVE_OPTION(enc, SRL_F_STRINGIFY_UNKNOWN) ) {
        STRLEN len;
        char *str;
        SV *stringified;
        SV *string_source;
        if (SRL_ENC_HAVE_OPTION(enc, SRL_F_WARN_UNKNOWN)) {
            /* In theory, we need to warn about stringifying this unsupported
             * item. However, if the SRL_F_NOWARN_UNKNOWN_OVERLOAD option is set,
             * then we DO NOT warn about stringifying this unsupported item if
             * it is an object with string overloading (assuming it's done on
             * purpose to stringify in cases like these).
             */
            if (!SRL_ENC_HAVE_OPTION(enc, SRL_F_NOWARN_UNKNOWN_OVERLOAD)
                 || !SvOBJECT(src)
                 || !Gv_AMG(SvSTASH(src)))
            {
                srl_callback_begin(aTHX_ enc, src, refsv);
                warn("Found type %u %"SVf"(0x%p), but it is not representable "
                     "by the Sereal encoding format; will encode as a "
                     "stringified form", (svt), SVfARG(srl_unsupported_type_name(aTHX_ src)), (src));
                srl_callback_end(aTHX_ enc);
            }
        }
        if (ref_rewrite_pos) {
            /* make sure we don't keep a reference to the thing that we do not
             * want to serialize around for REFP and ALIAS output */
            PTABLE_t *ref_seenhash= SRL_GET_REF_SEENHASH(enc);
            PTABLE_delete(ref_seenhash, src);
            if (weak_rewrite_ofs) {
                srl_buffer_char *weak_pos= enc->buf.body_pos + weak_rewrite_ofs;
                *weak_pos= (srl_buffer_char)((*weak_pos & SRL_HDR_TRACK_FLAG) |
                                             SRL_HDR_PAD);
                PTABLE_delete(SRL_GET_WEAK_SEENHASH(enc), src);
            }
            enc->buf.pos= enc->buf.body_pos + ref_rewrite_pos;
        }
        stringified = sv_2mortal(newSV(0));
        srl_callback_begin(aTHX_ enc, src, refsv);
        string_source = sv_2mortal(newSVsv_flags(ref_rewrite_pos ? refsv : src, 0));
        sv_copypv(stringified, string_source);
        srl_callback_end(aTHX_ enc);
        str = SvPV_nomg(stringified, len);
        srl_dump_pv(aTHX_ enc, str, len, SvUTF8(stringified));
    }
    else {
        croak("Found type %u %"SVf"(0x%p), but it is not representable "
              "by the Sereal encoding format", (svt), SVfARG(srl_unsupported_type_name(aTHX_ src)), (src));
    }
}

/* Dumps generic SVs and delegates
 * to more specialized functions for RVs, etc. */
/* TODO decide when to use the IV, when to use the PV, and when
 *      to use the NV slots of the SV.
 *      Safest simple solution seems "prefer string" (fuck dualvars).
 *      Potentially better but slower: If we would choose the string,
 *      then try int-to-string (respective float-to-string) conversion
 *      and strcmp. If same, then use int or float.
 */
static void
srl_dump_sv(pTHX_ srl_encoder_t *enc, SV *src)
{
    UV refcount;
    svtype svt;
    MAGIC *mg;
    AV *backrefs;
    SV* refsv= NULL;
    SV* replacement= NULL;
    UV weakref_ofs= 0;              /* preserved between loops */
    UV weak_rewrite_ofs= 0;         /* WEAKEN tag for the current RV traversal */
    SSize_t ref_rewrite_pos= 0;      /* preserved between loops - note SSize_t is a perl define */
    assert(src);

    /* >= rather than ==, so a limit of 0 still stops at the first level */
    if (expect_false( ++enc->recursion_depth >= enc->max_recursion_depth )) {
        croak("Hit maximum recursion depth (%"UVuf"), aborting serialization",
              (UV)enc->max_recursion_depth);
    }

redo_dump:
    mg= NULL;
    backrefs= NULL;
    svt = SvTYPE(src);
    refcount = SvREFCNT(src);
    DEBUG_ASSERT_BUF_SANE(&enc->buf);
    if ( SvMAGICAL(src) ) {
        /* An aliased magical value already has its wire representation.
         * Do not FETCH it again merely to emit an ALIAS/REFP to that value. */
        if (SvGMAGICAL(src) && enc->ref_seenhash) {
            const ptrdiff_t offset = (ptrdiff_t)PTABLE_fetch(enc->ref_seenhash, src);
            if (offset) {
                if (ref_rewrite_pos) {
                    enc->buf.pos = enc->buf.body_pos + ref_rewrite_pos;
                    srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_REFP, (UV)offset);
                } else {
                    srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_ALIAS, (UV)offset);
                }
                SRL_SET_TRACK_FLAG(*(enc->buf.body_pos + offset));
                --enc->recursion_depth;
                return;
            }
        }
        srl_getmagic(aTHX_ enc, src, refsv);
        svt = SvTYPE(src);
#ifdef HAS_HV_BACKREFS
        if (svt != SVt_PVHV)
#endif
            mg = mg_find(src, PERL_MAGIC_backref);
    }
#ifdef HAS_HV_BACKREFS
    if (expect_false( svt == SVt_PVHV && SvOOK(src) )) {
        backrefs= srl_hv_backreferences_p_safe(aTHX_ (HV *)src);
        if (DEBUGHACK) warn("backreferences %p", src);
    }
#endif
    if (expect_false( mg || backrefs )) {
        PTABLE_t *weak_seenhash= SRL_GET_WEAK_SEENHASH(enc);
        PTABLE_ENTRY_t *pe= PTABLE_find(weak_seenhash, src);
        if (!pe) {
            /* not seen it before */
            if (DEBUGHACK) warn("scalar %p - is weak referent, storing %"UVuf, src, weakref_ofs);
            /* if weakref_ofs is false we got here some way that holds a refcount on this item */
            PTABLE_store(weak_seenhash, src, INT2PTR(void *, weakref_ofs));
        } else {
            if (DEBUGHACK) warn("scalar %p - is weak referent, seen before value:%"UVuf" weakref_ofs:%"UVuf,
                    src, (UV)pe->value, (UV)weakref_ofs);
            if (pe->value)
                pe->value= INT2PTR(void *, weakref_ofs);
        }
        refcount++;
        weakref_ofs= 0;
    }

    /* check if we have seen this scalar before, and track it so
     * if we see it again we recognize it */
    if ( expect_false( refcount > 1 ) ) {
        if (src == &PL_sv_undef && enc->protocol_version >=3 ) {
            srl_buf_cat_char(&enc->buf, SRL_HDR_CANONICAL_UNDEF);
            --enc->recursion_depth;
            return;
        }
        else
        if (src == &PL_sv_yes) {
            srl_buf_cat_char(&enc->buf, SRL_HDR_TRUE);
            --enc->recursion_depth;
            return;
        }
        else
        if (src == &PL_sv_no) {
            srl_buf_cat_char(&enc->buf, SRL_HDR_FALSE);
            --enc->recursion_depth;
            return;
        }
        else {
            PTABLE_t *ref_seenhash= SRL_GET_REF_SEENHASH(enc);
            const ptrdiff_t oldoffset = (ptrdiff_t)PTABLE_fetch(ref_seenhash, src);
            if (expect_false(oldoffset)) {
                /* we have seen it before, so we do not need to bless it again */
                if (ref_rewrite_pos) {
                    if (DEBUGHACK) warn("ref to %p as %"UVuf, src, (UV)oldoffset);
                    enc->buf.pos= enc->buf.body_pos + ref_rewrite_pos;
                    srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_REFP, (UV)oldoffset);
                } else {
                    if (DEBUGHACK) warn("alias to %p as %"UVuf, src, (UV)oldoffset);
                    srl_buf_cat_varint(aTHX_ &enc->buf, SRL_HDR_ALIAS, (UV)oldoffset);
                }
                SRL_SET_TRACK_FLAG(*(enc->buf.body_pos + oldoffset));
                --enc->recursion_depth;
                return;
            }
            if (DEBUGHACK) warn("storing %p as %"UVuf, src, (UV)BODY_POS_OFS(&enc->buf));
            PTABLE_store(ref_seenhash, src, INT2PTR(void *, BODY_POS_OFS(&enc->buf)));
            if (SRL_ENC_HAVE_OPER_FLAG(enc, SRL_OF_ENCODER_HAS_CALLBACKS))
                srl_callback_hold(aTHX_ enc, src);
        }
    }

    if (expect_false( weakref_ofs != 0 )) {
        sv_dump(src);
        croak("Corrupted weakref? weakref_ofs should be 0, but got %"UVuf" (this should not happen)", weakref_ofs);
    }

    if (replacement) {
        if (SvROK(replacement))  {
            src= SvRV(replacement);
        } else {
            src= replacement;
        }
        replacement= NULL;
        svt = SvTYPE(src);
        /* plus one ensures that later on we get REFN/ARRAY and not ARRAYREF - This is horrible tho. needs to be revisited another day */
        refcount= SvREFCNT(src) + 1;
        /* We could, but do not do the following:*/
        /* goto redo_dump; */
        /* Probably a "proper" solution would, but there are nits there that I dont want to chase right now. */
    }

    /* --------------------------------- */
    if (enc->protocol_version >= 6 && SvVOK(src)) {
        srl_dump_vstring(aTHX_ enc, src, !ref_rewrite_pos);
    }
    else _SRL_IF_SIMPLE_DIRECT_DUMP_SV(enc, src, svt, !ref_rewrite_pos)
    else
#if defined(MODERN_REGEXP) && defined(REGEXP_NO_LONGER_POK)
    /* Only need to enter here if we have rather modern regexps AND they're
     * NO LONGER POK (5.17.6 and up). */
    if ( expect_false( svt == SVt_REGEXP ) ) {
        srl_dump_regexp(aTHX_ enc, src);
    }
    else
#endif
    if (SvROK(src)) {
        /* dump references */
        SV *referent= SvRV(src);
        weak_rewrite_ofs= 0;
/* assert()-like hack to be compiled out by default */
#ifndef NDEBUG
        if (!referent) {
            sv_dump(src);
            assert(referent);
        }
#endif
        if (expect_false( SvWEAKREF(src) )) {
            if (DEBUGHACK) warn("Is weakref %p", src);
            weakref_ofs= BODY_POS_OFS(&enc->buf);
            weak_rewrite_ofs= weakref_ofs;
            srl_buf_cat_char(&enc->buf, SRL_HDR_WEAKEN);
        }

        ref_rewrite_pos= BODY_POS_OFS(&enc->buf);

        if ( expect_false( SvOBJECT(referent) ) ) {
            HV *class_stash = SvSTASH(referent);
            int refused_regexp = SRL_ENC_HAVE_OPTION(enc, SRL_F_REFUSE_OBJECTS)
                && srl_is_canonical_regexp_object(aTHX_ referent);
            if (SRL_ENC_HAVE_OPTION(enc, SRL_F_CROAK_ON_BLESS))
                croak("Attempted to serialize blessed reference. Serializing objects "
                      "using Sereal::Encoder was explicitly disabled using the "
                      "'croak_on_bless' option.");
            if (SRL_ENC_HAVE_OPTION(enc, SRL_F_REFUSE_OBJECTS) && !refused_regexp)
                croak("Attempted to serialize object while refuse_objects is enabled");
            if (!SRL_ENC_HAVE_OPTION(enc, SRL_F_NO_BLESS_OBJECTS)
                    && !srl_class_allowed(aTHX_ enc, enc->allow_hash,
                        enc->allow_cb, class_stash, src, referent, 0))
                croak("Object class '%s' is not in allow_classes", HvNAME(class_stash));
            if ((enc->allow_hash || enc->allow_cb)
                    && (!SvROK(src) || SvRV(src) != referent
                        || SvSTASH(referent) != class_stash))
                croak("Object changed during allow_classes callback");
            /* Write bless operator with class name */
            /* An exempt regexp must stay a REGEXP, even if its package has
             * acquired a FREEZE method. */
            replacement= refused_regexp ? NULL :
                srl_get_frozen_object(aTHX_ enc, src, referent);
            if ((enc->allow_hash || enc->allow_cb)
                    && (!SvROK(src) || SvRV(src) != referent
                        || SvSTASH(referent) != class_stash))
                croak("Object changed during FREEZE callback");
            if (srl_dump_classname(aTHX_ enc, referent, replacement)) {
                /* 1 means we should not rewrite away the classname */
                ref_rewrite_pos= BODY_POS_OFS(&enc->buf);
            }
        }

        srl_buf_cat_char(&enc->buf, SRL_HDR_REFN);
        refsv= src;
        src= referent;

        if (DEBUGHACK) warn("Going to redo %p", src);
        goto redo_dump;
    }
    else
#ifndef MODERN_REGEXP
    if (
        svt == SVt_PVMG &&
        ((SvFLAGS(src) & (SVs_OBJECT|SVf_OK|SVs_GMG|SVs_SMG|SVs_RMG)) == (SVs_OBJECT|BFD_Svs_SMG_OR_RMG)) &&
        (mg = mg_find(src, PERL_MAGIC_qr))
    ) {
        /* Houston, we have a regex! */
        srl_dump_regexp(aTHX_ enc, (SV*)mg); /* yes the SV* cast makes me feel dirty too */
    }
    else
#endif
    if (svt == SVt_PVHV) {
        srl_dump_hv(aTHX_ enc, (HV *)src, refcount);
    }
    else
    if (svt == SVt_PVAV) {
        srl_dump_av(aTHX_ enc, (AV *)src, refcount);
    }
    else
    if ( ! SvOK(src) ) { /* undef and weird shit */
        if ( SRL_UNSUPPORTED_SvTYPE(svt) ) {
            /* we exclude magic, because magic sv's can be undef too */
            /* called when we find an unsupported type/reference. May either throw exception
             * or write ONE (nested or single) item to the buffer. */
            srl_handle_unsupported_svtype(aTHX_ enc, src, svt, refsv, ref_rewrite_pos, weak_rewrite_ofs);
        }
        else if (src == &PL_sv_undef && enc->protocol_version >= 3 ) {
            srl_buf_cat_char(&enc->buf, SRL_HDR_CANONICAL_UNDEF);
        } else {
            srl_buf_cat_char(&enc->buf, SRL_HDR_UNDEF);
        }
    }
    else {
        srl_handle_unsupported_svtype(aTHX_ enc, src, svt, refsv, ref_rewrite_pos, weak_rewrite_ofs);
    }
    --enc->recursion_depth;
}
