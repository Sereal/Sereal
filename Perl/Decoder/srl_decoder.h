#ifndef SRL_DECODER_H_
#define SRL_DECODER_H_

#include "EXTERN.h"
#include "perl.h"
#include "assert.h"
#include "srl_reader_types.h"

typedef struct srl_inthash * ptable_ptr;
typedef struct srl_decoder srl_decoder_t;

/* A class named in the document, found by the offset of its name. */
typedef struct srl_class_slot {
    SV *class_entry;                    /* stash, or the mortal class name while no
                                           such package exists; see srl_class_stash() */
    AV *objects;                        /* mortal AV of refs to bless into it */
} srl_class_slot_t;

#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
/* The Path family embeds a decoder with private state. A globally loaded core
 * Decoder must not interpose its entry points on this different layout. */
#define srl_validate_header_version_pv_len srl_p_validate_header_version_pv_len
#define srl_get_sereal_checksum            srl_p_get_sereal_checksum
#define srl_validate_sereal_checksum       srl_p_validate_sereal_checksum
#define srl_build_decoder_struct           srl_p_build_decoder_struct
#define srl_decode_into                    srl_p_decode_into
#define srl_decode_header_into             srl_p_decode_header_into
#define srl_decode_all_into                srl_p_decode_all_into
#define srl_decode_single_value            srl_p_decode_single_value
#define srl_destroy_decoder                srl_p_destroy_decoder
#define srl_clear_decoder_body_state       srl_p_clear_decoder_body_state
#define srl_decoder_destructor_hook        srl_p_destructor_hook

struct srl_partial_index {
    UV owners;
    srl_reader_char_ptr end;            /* full document, even during a bounded COPY */
    ptable_ptr object_offsets;          /* tracked offset -> enclosing OBJECT */
    ptable_ptr late_objects;            /* tracked offset -> later OBJECT wrapping a REFP */
    int indexed;
    int tie_regexp_state;               /* 0 unchecked, 1 lazy-safe, 2 needs eager Tie on old Perl */
};
#endif

struct srl_decoder {
    srl_reader_buffer_t buf;
    srl_reader_buffer_ptr pbuf;
    const unsigned char *save_pos;      /* used for COPY tags */

    U32 flags;                          /* flag-like options: See SRL_F_DECODER_* defines in srl_decoder.c */
    UV max_recursion_depth;             /* Configurable limit on the number of recursive calls we're willing to make */
    UV default_recursion_depth;         /* default the limit derives from, 0 if set explicitly */
    void *recursion_stack[2]; /* cached stack bottom and top, for the limit */
    UV max_num_hash_entries;            /* Configured maximum number of acceptable entries in a hash */
    UV max_num_array_entries;           /* Configured maximum number of acceptable entries in an array */
    UV max_string_length;               /* Configured maximum length of the string */
    UV max_uncompressed_size;           /* Configured maximum size for uncompressed data */
    ptable_ptr ref_seenhash;            /* ptr table for avoiding circular refs */
    ptable_ptr copy_strings;            /* COPY target position -> string whose buffer later COPYs share */
    AV *copy_strings_av;                /* owns the SVs in copy_strings */
#ifdef FOLLOW_REFERENCES_IF_NOT_STASHED
    struct srl_partial_index *partial_index; /* borrowed from the immutable Iterator document */
#endif
    ptable_ptr ref_thawhash;            /* ptr table for tracking which objects need to be thawed.
                                           key: AV* from thaw args
                                           value: mortal AV, [ HV *class_stash, SV *ref, ... ]
                                           note that the key is the SvRV() of the ref parameters
                                         */
    ptable_ptr ref_classes;             /* table of the classes we will bless into.
                                           key: ofs of the class name,
                                           value: its index in class_slots, plus one */
    struct srl_class_slot *class_slots; /* one per class name, reused between decodes */
    UV class_slots_used;
    UV class_slots_size;
    AV* weakref_av;
    AV* thaw_av;                        /* AV of refs which have to be thawed */

    HV* thaw_allow_hash;                /* set of class names allowed to be THAWed, or NULL */
    SV* thaw_allow_cb;                  /* coderef predicate (RV to CV) deciding THAW, or NULL */
    HV* allow_hash;                     /* classes allowed for ordinary blessing and THAW */
    SV* allow_cb;
    HV* track_classes;                  /* caller-owned counts of object tags */

    AV* alias_cache; /* used to cache integers of different sizes. */
    IV alias_varint_under;

    UV bytes_consumed;
    UV min_backref_offset;             /* First byte of the active body */
    UV recursion_depth;                 /* Recursion depth of current decoder */
    UV owed_bytes;                      /* Minimum bytes enclosing arrays/hashes have yet to read */
    U8 proto_version;
    U8 encoding_flags;
    U8 undef_deadly_policy;
    U8 packet_has_checksum;
    srl_checksum_config_t checksum;     /* checksum_policy and the keys indexed by checksum version */
    UV checksummed_packet_length;
    const U8 *checksummed_payload;
    U32 flags_readonly;
    SV *input_sv;                       /* SV whose PV the buffer points into, or NULL */
    const unsigned char *input_start;   /* PV of input_sv when the buffer was set up */
    STRLEN input_len;                   /* SvCUR of input_sv when the buffer was set up */
    void *zstd_dctx;                    /* lazily allocated ZSTD_DCtx for reusable decoder */
};

typedef struct {
    SV *sv;
    U32 hash;
} sv_with_hash;

/* utility routine */
IV srl_validate_header_version_pv_len(pTHX_ char *strdata, STRLEN len);
SV *srl_get_sereal_checksum(pTHX_ SV *src, UV offset);
int srl_validate_sereal_checksum(pTHX_ SV *src, SV *key, UV offset);

/* constructor; don't need destructor, this sets up a callback */
srl_decoder_t *srl_build_decoder_struct(pTHX_ HV *opt, sv_with_hash *options,
                                        const U8 *known_option_heads,
                                        const U8 *known_option_next);

/* main routines */
/* will return a mortal or the new contents of into if that isn't NULL */
SV *srl_decode_into(pTHX_ srl_decoder_t *dec, SV *src, SV *body_into, UV start_offset);
/* will return a mortal or the new contents of header_into if that isn't NULL */
SV *srl_decode_header_into(pTHX_ srl_decoder_t *dec, SV *src, SV *header_into, UV start_offset);
/* decode both header and body - must pass in two SVs to write into */
void srl_decode_all_into(pTHX_ srl_decoder_t *dec, SV *src, SV *header_into, SV *body_into, UV start_offset);
/* main recursive dump routine, for internal usage only!!! */
void srl_decode_single_value(pTHX_ srl_decoder_t *dec, SV* into, SV** container);

/* Explicit destructor */
void srl_destroy_decoder(pTHX_ srl_decoder_t *dec);

/* clean up after each document body */
void srl_clear_decoder_body_state(pTHX_ srl_decoder_t *dec);

/* destructor hook - called automagically */
void srl_decoder_destructor_hook(pTHX_ void *p);

/* Macro to assert that the type of an SV is complex enough to
 * be an RV. Differs on old perls since there used to be an RV type.
 */
#if PERL_VERSION < 12
#   define SVt_RV_FAKE SVt_RV
#else
#   define SVt_RV_FAKE SVt_IV
#endif

/* this is from sv.h in Perl core, which is for some reason guarded
 * by an ifdef PERL_CORE, which I am loathe to enable. */

#define SRL_prepare_SV_for_RV(sv)                                   \
    STMT_START {                                                    \
        if (SvTYPE(sv) < SVt_PV && SvTYPE(sv) != SVt_RV_FAKE)       \
            sv_upgrade(sv, SVt_RV_FAKE);                            \
        else if (SvTYPE(sv) >= SVt_PV) {                            \
            SvPV_free(sv);                                          \
            SvLEN_set(sv, 0);                                       \
            SvCUR_set(sv, 0);                                       \
        }                                                           \
    } STMT_END

/* If set, the decoder struct needs to be cleared instead of freed at
 * the end of a deserialization operation */
#define SRL_F_DECODER_REUSE                     0x00000001UL
/* If set, then the decoder is already in use and srl_decode_into will
 * clone its own new decoder. */
#define SRL_F_DECODER_DIRTY                     0x00000002UL
/* Non-persistent flag! */
#define SRL_F_DECODER_NEEDS_FINALIZE            0x00000004UL
/* Non-persistent flag! */
#define SRL_F_DECODER_DECOMPRESS_SNAPPY         0x00000008UL
/* Non-persistent flag! */
#define SRL_F_DECODER_DECOMPRESS_ZLIB           0x00000010UL
/* Persistent flag: Make the decoder REFUSE Snappy-compressed documents */
#define SRL_F_DECODER_REFUSE_SNAPPY             0x00000020UL
/* Persistent flag: Make the decoder REFUSE zlib-compressed documents */
#define SRL_F_DECODER_REFUSE_ZLIB               0x00000040UL
/* Persistent flag: Make the decoder REFUSE objects */
#define SRL_F_DECODER_REFUSE_OBJECTS            0x00000080UL
/* Persistent flag: Make the decoder validate UTT8 strings */
#define SRL_F_DECODER_VALIDATE_UTF8             0x00000100UL
/* Persistent flag: Make the decoder forget to bless */
#define SRL_F_DECODER_NO_BLESS_OBJECTS          0x00000200UL
/* Persistent flag: Destructive incremental parsing */
#define SRL_F_DECODER_DESTRUCTIVE_INCREMENTAL   0x00000400UL
/* Non-persistent flag: The current packet is using protocol version 1 */
#define SRL_F_DECODER_PROTOCOL_V1               0x00000800UL
/* Persistent flag: alias small integer values in Hashes and Arrays */
#define SRL_F_DECODER_ALIAS_SMALLINT            0x00001000UL
/* Persistent flag: use PL_sv_undef for undef values in Hashes and Arrays */
#define SRL_F_DECODER_ALIAS_VARINT              0x00002000UL
/* Persistent flag: use PL_sv_undef as many places as possible */
#define SRL_F_DECODER_USE_UNDEF                 0x00004000UL
/* Persistent flag: set all SV readonly */
#define SRL_F_DECODER_SET_READONLY              0x00008000UL
/* Persistent flag: set non-ref SV readonly */
#define SRL_F_DECODER_SET_READONLY_SCALARS      0x00010000UL
/* Non-persistent flag! */
#define SRL_F_DECODER_DECOMPRESS_ZSTD           0x00020000UL
/* Persistent flag: Make the decoder REFUSE zstd-compressed documents */
#define SRL_F_DECODER_REFUSE_ZSTD               0x00040000UL
/* Persistent flag: Make the decoder forget to thaw */
#define SRL_F_DECODER_NO_THAW_OBJECTS           0x00080000UL

/* If set, a frozen object whose class is not in the thaw allow-list is not
 * THAWed but instead yielded as the raw arg array (as no_thaw_objects does).
 * If not set (the default), a disallowed class causes an exception. */
#define SRL_F_DECODER_THAW_DENY_RAW             0x00100000UL
/* Persistent flag: read legacy native-order floating-point payloads. */
#define SRL_F_DECODER_USE_NATIVE_FLOATS         0x00200000UL
#define SRL_F_DECODER_FLOAT_BYTEORDER_SET       0x00400000UL
#define SRL_F_DECODER_BIG_ENDIAN_FLOATS         0x00800000UL
/* Explicit caller trust permits unidentified native storage on a matching ABI. */
#define SRL_F_DECODER_ALLOW_UNKNOWN_LONG_DOUBLE 0x01000000UL

#define SRL_UNDEF_DEADLY_UNDEF 0
#define SRL_UNDEF_DEADLY_WARN  1
#define SRL_UNDEF_DEADLY_DIE   2


#define SRL_F_DECODER_ALIAS_CHECK_FLAGS   ( SRL_F_DECODER_ALIAS_SMALLINT | SRL_F_DECODER_ALIAS_VARINT | SRL_F_DECODER_USE_UNDEF )
#define SRL_F_DECODER_READONLY_FLAGS   ( SRL_F_DECODER_SET_READONLY | SRL_F_DECODER_SET_READONLY_SCALARS )

#define SRL_DEC_HAVE_OPTION(dec, flag_num) ((dec)->flags & flag_num)
#define SRL_DEC_SET_OPTION(dec, flag_num) ((dec)->flags |= flag_num)
#define SRL_DEC_UNSET_OPTION(dec, flag_num) ((dec)->flags &= ~flag_num)
#define SRL_DEC_VOLATILE_FLAGS (SRL_F_DECODER_NEEDS_FINALIZE|SRL_F_DECODER_DECOMPRESS_SNAPPY|SRL_F_DECODER_PROTOCOL_V1|SRL_F_DECODER_DIRTY|SRL_F_DECODER_DECOMPRESS_ZLIB|SRL_F_DECODER_DECOMPRESS_ZSTD)
#define SRL_DEC_RESET_VOLATILE_FLAGS(dec) ((dec)->flags &= ~SRL_DEC_VOLATILE_FLAGS)

#define IS_IV_ALIAS(dec,iv)             \
(                                       \
    ((dec)->alias_varint_under) &&      \
    ((iv) >= -16 )&&                    \
    ((iv) < (dec)->alias_varint_under)  \
)

/* Options Parsing related code */
#define SRL_OPTION_INDEX_BUCKETS 64
#define SRL_INIT_OPTION(idx, str) STMT_START {                          \
    MY_CXT.options[idx].sv = newSVpvn((str ""), (sizeof(str) - 1));     \
    PERL_HASH(MY_CXT.options[idx].hash, (str ""), (sizeof(str) - 1));   \
    {                                                                   \
        U32 bucket = MY_CXT.options[idx].hash & (SRL_OPTION_INDEX_BUCKETS - 1); \
        MY_CXT.known_option_next[idx] = MY_CXT.known_option_heads[bucket]; \
        MY_CXT.known_option_heads[bucket] = (idx) + 1;                   \
    }                                                                   \
} STMT_END

/* NOTE WELL: WHEN YOU ADD AN OPTION YOU **MUST** ADD A
 * CORRESPONDING CALL TO SRL_INIT_OPTION() to Decoder.xs */


#define SRL_DEC_OPT_STR_ALIAS_SMALLINT              "alias_smallint"
#define SRL_DEC_OPT_IDX_ALIAS_SMALLINT              0

#define SRL_DEC_OPT_STR_ALIAS_VARINT_UNDER          "alias_varint_under"
#define SRL_DEC_OPT_IDX_ALIAS_VARINT_UNDER          1

#define SRL_DEC_OPT_STR_DESTRUCTIVE_INCREMENTAL     "incremental"
#define SRL_DEC_OPT_IDX_DESTRUCTIVE_INCREMENTAL     2

#define SRL_DEC_OPT_STR_MAX_NUM_HASH_ENTRIES        "max_num_hash_entries"
#define SRL_DEC_OPT_IDX_MAX_NUM_HASH_ENTRIES        3

#define SRL_DEC_OPT_STR_MAX_RECURSION_DEPTH         "max_recursion_depth"
#define SRL_DEC_OPT_IDX_MAX_RECURSION_DEPTH         4

#define SRL_DEC_OPT_STR_NO_BLESS_OBJECTS            "no_bless_objects"
#define SRL_DEC_OPT_IDX_NO_BLESS_OBJECTS            5

#define SRL_DEC_OPT_STR_REFUSE_OBJECTS              "refuse_objects"
#define SRL_DEC_OPT_IDX_REFUSE_OBJECTS              6

#define SRL_DEC_OPT_STR_REFUSE_SNAPPY               "refuse_snappy"
#define SRL_DEC_OPT_IDX_REFUSE_SNAPPY               7

#define SRL_DEC_OPT_STR_REFUSE_ZLIB                 "refuse_zlib"
#define SRL_DEC_OPT_IDX_REFUSE_ZLIB                 8

#define SRL_DEC_OPT_STR_SET_READONLY                "set_readonly"
#define SRL_DEC_OPT_IDX_SET_READONLY                9

#define SRL_DEC_OPT_STR_SET_READONLY_SCALARS        "set_readonly_scalars"
#define SRL_DEC_OPT_IDX_SET_READONLY_SCALARS        10

#define SRL_DEC_OPT_STR_USE_UNDEF                   "use_undef"
#define SRL_DEC_OPT_IDX_USE_UNDEF                   11

#define SRL_DEC_OPT_STR_VALIDATE_UTF8               "validate_utf8"
#define SRL_DEC_OPT_IDX_VALIDATE_UTF8               12

#define SRL_DEC_OPT_STR_REFUSE_ZSTD                 "refuse_zstd"
#define SRL_DEC_OPT_IDX_REFUSE_ZSTD                 13

#define SRL_DEC_OPT_STR_MAX_NUM_ARRAY_ENTRIES       "max_num_array_entries"
#define SRL_DEC_OPT_IDX_MAX_NUM_ARRAY_ENTRIES       14

#define SRL_DEC_OPT_STR_MAX_STRING_LENGTH           "max_string_length"
#define SRL_DEC_OPT_IDX_MAX_STRING_LENGTH           15

#define SRL_DEC_OPT_STR_MAX_UNCOMPRESSED_SIZE       "max_uncompressed_size"
#define SRL_DEC_OPT_IDX_MAX_UNCOMPRESSED_SIZE       16

#define SRL_DEC_OPT_STR_NO_THAW_OBJECTS            "no_thaw_objects"
#define SRL_DEC_OPT_IDX_NO_THAW_OBJECTS            17

#define SRL_DEC_OPT_STR_THAW_ALLOW_CLASSES         "thaw_allow_classes"
#define SRL_DEC_OPT_IDX_THAW_ALLOW_CLASSES         18

#define SRL_DEC_OPT_STR_THAW_DENY_ACTION           "thaw_deny_action"
#define SRL_DEC_OPT_IDX_THAW_DENY_ACTION           19

#define SRL_DEC_OPT_STR_CHECKSUM_KEY_V1            "checksum_key_v1"
#define SRL_DEC_OPT_IDX_CHECKSUM_KEY_V1            20
#define SRL_DEC_OPT_STR_CHECKSUM_KEY_V2            "checksum_key_v2"
#define SRL_DEC_OPT_IDX_CHECKSUM_KEY_V2            21
#define SRL_DEC_OPT_STR_CHECKSUM_POLICY             "checksum_policy"
#define SRL_DEC_OPT_IDX_CHECKSUM_POLICY             22
#define SRL_DEC_OPT_STR_CHECKSUM_KEY_V3             "checksum_key_v3"
#define SRL_DEC_OPT_IDX_CHECKSUM_KEY_V3             23
#define SRL_DEC_OPT_STR_UNDEF_DEADLY_POLICY         "undef_deadly_policy"
#define SRL_DEC_OPT_IDX_UNDEF_DEADLY_POLICY         24

#define SRL_DEC_OPT_STR_UNKNOWN_OPTION_POLICY       "unknown_option_policy"
#define SRL_DEC_OPT_IDX_UNKNOWN_OPTION_POLICY       25

#define SRL_DEC_OPT_STR_CHECKSUM_KEY                "checksum_key"
#define SRL_DEC_OPT_IDX_CHECKSUM_KEY                26
#define SRL_DEC_OPT_STR_CHECKSUM_MODE               "checksum_mode"
#define SRL_DEC_OPT_IDX_CHECKSUM_MODE               27

/* NOTE WELL: WHEN YOU ADD AN OPTION YOU **MUST** ADD A
 * CORRESPONDING CALL TO SRL_INIT_OPTION() to Decoder.xs */

#define SRL_DEC_OPT_STR_LEGACY_FLOAT_BYTEORDER           "legacy_float_byteorder"
#define SRL_DEC_OPT_IDX_LEGACY_FLOAT_BYTEORDER           28

#define SRL_DEC_OPT_STR_ALLOW_UNKNOWN_LONG_DOUBLE       "allow_unknown_long_double"
#define SRL_DEC_OPT_IDX_ALLOW_UNKNOWN_LONG_DOUBLE       29

#define SRL_DEC_OPT_STR_ALLOWED_CLASSES             "allowed_classes"
#define SRL_DEC_OPT_IDX_ALLOWED_CLASSES             30

#define SRL_DEC_OPT_STR_PARANOID                    "paranoid"
#define SRL_DEC_OPT_IDX_PARANOID                    31

#define SRL_DEC_OPT_STR_ALLOW_CLASSES               "allow_classes"
#define SRL_DEC_OPT_IDX_ALLOW_CLASSES               32

#define SRL_DEC_OPT_STR_TRACK_CLASSES               "track_classes"
#define SRL_DEC_OPT_IDX_TRACK_CLASSES               33

#define SRL_DEC_OPT_COUNT                           34

#if ((PERL_VERSION > 10) || (PERL_VERSION == 10 && PERL_SUBVERSION > 1 ))
#   define MODERN_REGEXP
#   define REGEXP_HAS_P_MODIFIER
#   define REGEXP_TYPE  "MODERN_REGEXP"
#elif PERL_VERSION == 10
#   define TRANSITION_REGEXP
#   define REGEXP_HAS_P_MODIFIER
#   define REGEXP_TYPE  "TRANSITION_REGEXP"
#else
#   define OLD_REGEXP
#   define REGEXP_TYPE  "OLD_REGEXP"
#endif

#endif
