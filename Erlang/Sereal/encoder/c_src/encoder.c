#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <math.h>

#include "erl_nif.h"
#include "srl_protocol.h"

#include "snappy/csnappy_compress.c"

#include "miniz.h"

#include "utils.h"

#include "zstd/zstd.h"

/* srl_siphash.h is written against Perl's headers */
#include <stdint.h>
#define U64TYPE uint64_t
#define SRL_STATIC_INLINE static inline
#include "srl_siphash.h"

#define PARSE_ERROR(MSG) parse_error( sereal_constants, env, MSG, term )  
                                     
typedef struct {
    ErlNifBinary buffer;
    int          owns_buffer; /* until the result binary takes it over */
    unsigned int index;

    int options;

    int zlib_level;
    int snappy_level;

    int zstd_level;     /* {zstd, Level}; -1 when unused */

    int checksum_mode;  /* checksum type 0-2 ({checksum_mode, v1|v2|v3}); -1 for none */
    int has_checksum_key;
    unsigned char checksum_key[16];

    int version;        /* protocol version written, {protocol, N}; 3 by default */
    int utf8_binaries;  /* {utf8_binaries}: write UTF-8 text binaries as STR_UTF8 */
    
    int bytes_per_iteration;

} EncoderData;

static int get_type(ErlNifEnv*, SerealConstants*, ERL_NIF_TERM);

static int init_encoder_data(EncoderData* encoder_data);

static ERL_NIF_TERM parse_options(ErlNifEnv* env, SerealConstants *st, EncoderData* encoder_data, ERL_NIF_TERM options);

static void prepend(EncoderData *encoder_data, char* buffer, int len);
static void write_byte(EncoderData* encoder_data, unsigned char c);
static void write_n_bytes(EncoderData* encoder_data, char *cs, int len);
static void write_header(ErlNifEnv* env, EncoderData* encoder_data);

static void encode_varint(ErlNifUInt64);

static ERL_NIF_TERM zlib_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data);
static ERL_NIF_TERM snappy_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data);
static ERL_NIF_TERM zstd_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data);
static ERL_NIF_TERM add_checksum(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data);

ERL_NIF_TERM srl_encoder_setup(ErlNifEnv* env, int count, const ERL_NIF_TERM arguments[]);
ERL_NIF_TERM srl_encoder_parse(ErlNifEnv* env, int count, const ERL_NIF_TERM arguments[]);

static ERL_NIF_TERM encoder_finalize(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData *encoder_data);
static int map_key_to_binary(ErlNifEnv *env, ERL_NIF_TERM key, int utf8, ERL_NIF_TERM *out);
static int map_key_canonical(ErlNifEnv *env, ERL_NIF_TERM key_bin, int utf8, ERL_NIF_TERM *out);

static void encoder_destroy(ErlNifEnv* env, void* obj);

/* The version this encoder writes unless {protocol, N} asks for another.
 * It must not follow SRL_PROTOCOL_VERSION from the shared header, which moves
 * with Perl. v3 is the oldest that allows zlib; later versions change only
 * how negative integers, booleans and doubles are written. */
#define SRL_ERLANG_PROTOCOL_VERSION 3

static int host_is_le(void) {
    const unsigned short one = 1;
    return *(const unsigned char *) &one == 1;
}

/* Valid UTF-8 (no overlongs, surrogates or code points past U+10FFFF) with
 * at least one non-ASCII character: text that Perl should see as characters.
 * Pure ASCII stays BINARY, as Perl writes it. */
static int is_utf8_text(const unsigned char *p, size_t n) {
    size_t i = 0;
    int wide = 0;
    while (i < n) {
        unsigned char c = p[i];
        size_t len;
        unsigned int cp;
        if (c < 0x80) { i++; continue; }
        wide = 1;
        if      (c >= 0xC2 && c <= 0xDF) { len = 2; cp = c & 0x1F; }
        else if (c >= 0xE0 && c <= 0xEF) { len = 3; cp = c & 0x0F; }
        else if (c >= 0xF0 && c <= 0xF4) { len = 4; cp = c & 0x07; }
        else return 0;
        if (i + len > n) return 0;
        size_t k;
        for (k = 1; k < len; k++) {
            if ((p[i + k] & 0xC0) != 0x80) return 0;
            cp = (cp << 6) | (p[i + k] & 0x3F);
        }
        if (  (len == 3 && cp < 0x800) || (len == 4 && (cp < 0x10000 || cp > 0x10FFFF))
           || (cp >= 0xD800 && cp <= 0xDFFF) )
            return 0;
        i += len;
    }
    return wide;
}

enum TAGS {
    SMALL_POS,
    SMALL_NEG,
    VARINT,
    ZIGZAG,
    FLOAT, // not supported
    DOUBLE, 
    LONG_DOUBLE, // not supported
    UNDEF,
    BINARY, 
    ATOM,
    BOOLEAN,
    LIST,
    TUPLE,
    MAP,
    TUPLE_MAP
};

#define BUF_SIZE 4096
/* scratch for varints, atom names and Snappy's working memory; NIF calls
 * run concurrently on several scheduler threads, so each needs its own */
static _Thread_local char buffer[BUF_SIZE];
static _Thread_local int varint_len;

static int
load(ErlNifEnv* env, void** priv, ERL_NIF_TERM info)
{
    SerealConstants* st = enif_alloc(sizeof(SerealConstants));
    if(st == NULL) {
        // no diagnostics?
        return 1;
    }

    init_sereal_constants(env, st);
    st->resource_encoder = enif_open_resource_type (
                               env,
                               NULL,
                               "encoder",
                               encoder_destroy,
                               ERL_NIF_RT_CREATE | ERL_NIF_RT_TAKEOVER,
                               NULL
                           );

    *priv = (void*) st;

    return 0;
}

static int
reload(ErlNifEnv* env, void** priv, ERL_NIF_TERM info)
{
    return 0;
}

static int
upgrade(ErlNifEnv* env, void** priv, void** old_priv, ERL_NIF_TERM info)
{
    return load(env, priv, info);
}

static void
unload(ErlNifEnv* env, void* priv)
{
    enif_free(priv);
    return;
}

static ErlNifFunc funcs[] =
{
    {"srl_encoder_setup",   2, srl_encoder_setup},
    {"srl_encoder_parse",   2, srl_encoder_parse},
};

ERL_NIF_INIT(encoder, funcs, &load, &reload, &upgrade, &unload);

ERL_NIF_TERM srl_encoder_setup(ErlNifEnv* env, int count, const ERL_NIF_TERM arguments[]) {

    debug_print("Starting...\n");

    SerealConstants* sereal_constants = enif_priv_data(env);
    EncoderData *encoder_data = (EncoderData*) enif_alloc_resource( sereal_constants->resource_encoder, 
                                                                    sizeof(EncoderData) );
    if ( encoder_data == NULL ) {
        return make_error(sereal_constants, env, "Allocation for EncoderData failed");
    }

    ERL_NIF_TERM error = 0;
    encoder_data->owns_buffer = 0;
    if ( !init_encoder_data(encoder_data) ) {
        enif_release_resource(encoder_data);
        return make_error(sereal_constants, env, "Initialization for EncoderData failed");
    }

    if ( error = parse_options(env, sereal_constants, encoder_data, arguments[1]) ) {
        enif_release_resource(encoder_data);
        return error;
    }

    ERL_NIF_TERM encoder_resource = enif_make_resource(env, encoder_data);

    ERL_NIF_TERM result = enif_make_tuple3(
                            env,
                            sereal_constants->atom_partial,
                            arguments[0],
                            encoder_resource
                          );

    debug_print("Releasing resource\n");
    enif_release_resource(encoder_data);

    return result;
}

ERL_NIF_TERM srl_encoder_parse(ErlNifEnv* env, int count, const ERL_NIF_TERM arguments[]) {

    debug_print("Starting...\n");

    SerealConstants* sereal_constants = enif_priv_data(env);

    ERL_NIF_TERM input            = arguments[0];
    ERL_NIF_TERM encoder_resource = arguments[1];

    if ( !enif_is_list(env, input) ) {
        return make_error(sereal_constants, env, "Ill-formed input: expected a list");
    }

    EncoderData* encoder_data = NULL;

    if ( !enif_get_resource(env, encoder_resource, sereal_constants->resource_encoder, (void**) &encoder_data) ) {
        return make_error(sereal_constants, env, "Failed to convert resource to EncoderData");
    }

    int          index;
    int          intValue;
    char         charValue;
    char        *charPtr;
    double       dblValue;
    unsigned     uintValue;
    ErlNifBinary binValue;
    ErlNifSInt64 int64Value;
    ErlNifUInt64 uint64Value;

    int previous_size = 0;
    int reported = encoder_data->index;

    /* Loop until the work list is empty. Recounting it after every item
     * made encoding a list of n elements cost O(n^2). */
    while ( !enif_is_empty_list(env, input) ) {

        /* 1. Check whether to return to Erlang space. Report only the
         * output written since the last report: measuring the whole
         * document made every call past bytes_per_iteration yield before
         * encoding anything, so large documents never finished. */
        int used = encoder_data->index - reported;
        if ( used * 10 >= encoder_data->bytes_per_iteration ) {
            reported = encoder_data->index;
        } else {
            used = 0;
        }
        if ( used && consume_timeslice(env, used, encoder_data->bytes_per_iteration) ) {

            debug_print("Yielding the process\n");
            return enif_make_tuple3(
                        env,
                        sereal_constants->atom_partial,
                        input,
                        encoder_resource
                      );
        }


        ERL_NIF_TERM term;

        /* 2. Fetch next item to encode */
        if ( !enif_get_list_cell(env, input, &term, &input) ){
            return parse_error( sereal_constants, env, "Input is expected to be list", input );
        }

        /* 3. Encode */
        switch (get_type(env, sereal_constants, term)) {

            case SMALL_NEG:
                debug_print("matched type = SMALL-NEG\n");
                if ( !enif_get_int(env, term, &intValue) ) {
                    return PARSE_ERROR( "Failed to extract integer value" );
                }
                intValue += 32;
                write_byte(encoder_data, (char)intValue);
                break;

            case SMALL_POS:
                debug_print("matched type = SMALL-POS\n");
                if ( !enif_get_int(env, term, &intValue) ){
                    return PARSE_ERROR( "Failed to extract integer value" );
                }
                write_byte(encoder_data, (char) intValue);
                break;

            case ZIGZAG:
                debug_print("matched type = ZIGZAG\n");
                if ( !enif_get_int64(env, term, &int64Value) ){
                    return PARSE_ERROR( "Failed to extract integer value" );
                }

                if (encoder_data->version >= 6) {
                    /* v6+: NEG_VARINT holds the magnitude, 1 .. 2**63 */
                    write_byte(encoder_data, SRL_HDR_NEG_VARINT);
                    encode_varint((ErlNifUInt64) -(int64Value + 1) + 1);
                    write_n_bytes(encoder_data, buffer, varint_len);
                    break;
                }

                write_byte(encoder_data, SRL_HDR_ZIGZAG);

                /* a. convert to zigzag format: 2*|n| - 1 for negative n, computed
                 *    unsigned so magnitudes past 32 bits and INT64_MIN survive */
                uint64Value = ((ErlNifUInt64) -(int64Value + 1) << 1) | 1;

                /* b. encode as varint */
                encode_varint(uint64Value);
                write_n_bytes(encoder_data, buffer, varint_len);

                break;

            case VARINT:
                debug_print("matched_type = VARINT\n");
                if ( !enif_get_uint64(env, term, &uint64Value) ){
                    return PARSE_ERROR( "Failed to extract integer value" );
                }

                write_byte(encoder_data, SRL_HDR_VARINT);

                encode_varint(uint64Value);
                write_n_bytes(encoder_data, buffer, varint_len);

                break;

            case DOUBLE:
                debug_print("matched_type = DOUBLE\n");

                if ( !enif_get_double(env, term, &dblValue) ) {
                    return PARSE_ERROR( "Failed to extract double value" );
                }

                write_byte(encoder_data, SRL_HDR_DOUBLE);

                charPtr = (char*) &dblValue;
                if (encoder_data->version >= 7 && !host_is_le()) {
                    /* v7 doubles are little endian on every host */
                    char le[8];
                    int i;
                    for (i = 0; i < 8; i++) le[i] = charPtr[7 - i];
                    write_n_bytes(encoder_data, le, 8);
                } else {
                    write_n_bytes(encoder_data, charPtr, 8);
                }

                break;

            case UNDEF:
                debug_print("matched_type = UNDEF\n");
                write_byte(encoder_data, SRL_HDR_UNDEF);
                break;

            case BOOLEAN:

                debug_print("matched_type = BOOLEAN\n");

                /* v5+ has YES and NO, the booleans Perl 5.36+ and the other
                 * ports read as true and false */
                if (encoder_data->version >= 5)
                    charValue = !enif_compare(term, sereal_constants->atom_true)
                              ? SRL_HDR_YES
                              : SRL_HDR_NO;
                else
                    charValue = !enif_compare(term, sereal_constants->atom_true)
                              ? SRL_HDR_TRUE
                              : SRL_HDR_FALSE;

                write_byte(encoder_data, charValue);

                break;

            case BINARY:
                debug_print("matched_type = BINARY\n");

                if ( !enif_inspect_binary(env, term, &binValue) ) {
                    return PARSE_ERROR( "Ill-formed binary: failed to read" );
                }

                if ( encoder_data->utf8_binaries && is_utf8_text(binValue.data, binValue.size) ) {
                    write_byte(encoder_data, SRL_HDR_STR_UTF8);
                    encode_varint(binValue.size);
                    write_n_bytes(encoder_data, buffer, varint_len);

                /* default BINARY tag */
                } else if ( binValue.size <= 31 ) {
                    write_byte(encoder_data, binValue.size + SRL_HDR_SHORT_BINARY_LOW);

                } else {
                    write_byte(encoder_data, SRL_HDR_BINARY);

                    /* encode length */
                    encode_varint(binValue.size);
                    write_n_bytes(encoder_data, buffer, varint_len);
                }

                write_n_bytes(encoder_data, binValue.data, binValue.size);

                break;

            case ATOM:
                /* Encode atom as a string */
                debug_print("matched_type = ATOM\n");

                if ( !enif_get_atom_length(env, term, &uintValue, ERL_NIF_LATIN1) ) {
                    return PARSE_ERROR( "Ill-formed atom: failed to get length" );
                }

                /* default BINARY tag */
                if ( uintValue <= 31 ) {
                    write_byte(encoder_data, uintValue + SRL_HDR_SHORT_BINARY_LOW);

                } else {
                    write_byte(encoder_data, SRL_HDR_BINARY);

                    /* encode length */
                    encode_varint(uintValue);
                    write_n_bytes(encoder_data, buffer, varint_len);
                }

                if ( !enif_get_atom(env, term, buffer, uintValue + 1, ERL_NIF_LATIN1) ) {
                    return PARSE_ERROR( "Ill-formed atom");
                }
 
                write_n_bytes(encoder_data, buffer, uintValue);

                break;

            case LIST /* ARRAY */ : {
                debug_print("matched_type = LIST\n");
                
                if ( !enif_get_list_length(env, term, &uintValue) ) {
                    return PARSE_ERROR( "Ill-formed list: failed to get the length" );
                }

                if ( uintValue <= 15 ) {
                    /* ARRAY_REF0..15 */
                    write_byte(encoder_data, uintValue + SRL_HDR_ARRAYREF_LOW);
                
                }  else {
                    write_byte(encoder_data, SRL_HDR_REFN);    
                    write_byte(encoder_data, SRL_HDR_ARRAY);    

                    /* encode length */
                    encode_varint(uintValue);
                    write_n_bytes(encoder_data, buffer, varint_len);
                }

                /* Add list elements to unparse list of input, but before reverse it */
                enif_make_reverse_list(env, term, &term);

                ERL_NIF_TERM head;
                for (index = 0; index < uintValue; index++) {
                    enif_get_list_cell(env, term, &head, &term);
                    input = enif_make_list_cell(env, head, input);
                }
            }
            break;

            case TUPLE: {
                /* we pass tuple(tuple, array) back to erlang to convert it to list, useful for arrays(which are module based) */
                 return enif_make_tuple4(
                        env,
                        sereal_constants->atom_convert,
                        input,
                        encoder_resource,
                        term
                      );
            }
            break;

#if SEREAL_MAP_SUPPORT
            case MAP: {
                debug_print("matched_type = MAP\n");
                
                size_t map_size = 0;
                if ( !enif_get_map_size(env, term, &map_size) ) {
                    return PARSE_ERROR( "Ill-formed map: failed to get size" );
                }

                if ( map_size <= 15 ) {
                    /* HASH_REF0..15 */
                    write_byte(encoder_data, map_size + SRL_HDR_HASHREF_LOW);
                
                }  else {
                    write_byte(encoder_data, SRL_HDR_REFN);    
                    write_byte(encoder_data, SRL_HDR_HASH);    

                    /* encode length */
                    encode_varint(map_size);
                    write_n_bytes(encoder_data, buffer, varint_len);
                }

                ErlNifMapIterator iterator;
                if ( !enif_map_iterator_create(env, term, &iterator, ERL_NIF_MAP_ITERATOR_HEAD) ) {
                    return PARSE_ERROR( "Ill-formed map: failed to get iterator" );
                }

                /* converted keys seen so far: two keys of a valid map, say
                 * 1 and <<"1">>, can become the same string, and a reader
                 * would silently keep only one of the values */
                ERL_NIF_TERM seen = enif_make_new_map(env);
                ERL_NIF_TERM key, value;
                if ( map_size > 0 ) do {
                    if ( !enif_map_iterator_get_pair(env, &iterator, &key, &value) ) {
                        enif_map_iterator_destroy(env, &iterator);
                        return PARSE_ERROR( "Ill-formed map: failed to get pair" );
                    }

                    ERL_NIF_TERM key_bin, canon;
                    if ( !map_key_to_binary(env, key, encoder_data->utf8_binaries, &key_bin) ) {
                        enif_map_iterator_destroy(env, &iterator);
                        return parse_error( sereal_constants, env,
                                            "Map key must be a binary, a Latin-1 atom or a 64-bit integer", key );
                    }
                    /* Binary keys of one map are distinct bytes, so without
                     * utf8_binaries only a converted key can clash, with one
                     * of them or with another converted key. With it, two
                     * binary keys can also be the same characters. */
                    if ( encoder_data->utf8_binaries || !enif_is_binary(env, key) ) {
                        ERL_NIF_TERM ignored;
                        if (  !map_key_canonical(env, key_bin, encoder_data->utf8_binaries, &canon)
                           || (!encoder_data->utf8_binaries && enif_get_map_value(env, term, canon, &ignored))
                           || enif_get_map_value(env, seen, canon, &ignored)
                           || !enif_make_map_put(env, seen, canon, key, &seen) ) {
                            enif_map_iterator_destroy(env, &iterator);
                            return parse_error( sereal_constants, env,
                                                "Map keys clash once written as strings", key );
                        }
                    }

                    /* add `value`, then `key` to the input stack */
                    input = enif_make_list_cell(env, value, input);
                    input = enif_make_list_cell(env, key_bin, input);

                } while ( enif_map_iterator_next(env, &iterator) );
                enif_map_iterator_destroy(env, &iterator);
            }
            break;
#endif /* SEREAL_MAP_SUPPORT */

            case TUPLE_MAP: {
                debug_print("matched_type = TUPLE-MAP\n");

                const ERL_NIF_TERM* tuple;
                if( !enif_get_tuple(env, term, &intValue, &tuple) ){
                    return PARSE_ERROR( "Ill-formed tuple based map" );
                }

                ERL_NIF_TERM pair_list = tuple[0];

                if ( !enif_get_list_length(env, pair_list, &uintValue) ){
                    return PARSE_ERROR( "Ill-formed tuple based map" );
                }
                
                if ( uintValue <= 15 ) {
                    /* HASH_REF0..15 */
                    write_byte(encoder_data, uintValue + SRL_HDR_HASHREF_LOW);
                
                }  else {
                    write_byte(encoder_data, SRL_HDR_REFN);    
                    write_byte(encoder_data, SRL_HDR_HASH);    

                    /* encode length */
                    encode_varint(uintValue);
                    write_n_bytes(encoder_data, buffer, varint_len);
                }

                ERL_NIF_TERM head;
                ERL_NIF_TERM tail = pair_list;
                /* a pair list can repeat a key outright, or two keys can
                 * become the same string; either way a reader would keep
                 * only one of the values */
                ERL_NIF_TERM seen = enif_make_new_map(env);

                while ( uintValue-- ) {

                    if ( !enif_get_list_cell(env, tail, &head, &tail) ) {
                        return parse_error( sereal_constants,
                                            env,
                                            "Failed to extract map key-value pair",
                                            tail );
                    }

                    const ERL_NIF_TERM* key_value;
                    if ( !enif_get_tuple(env, head, &index, &key_value) || index != 2 ) {
                        return parse_error( sereal_constants,
                                            env,
                                            "Wrongly formatted key-value pair",
                                            head );
                    }

                    ERL_NIF_TERM key_bin, canon;
                    if ( !map_key_to_binary(env, key_value[0], encoder_data->utf8_binaries, &key_bin) ) {
                        return parse_error( sereal_constants, env,
                                            "Map key must be a binary, a Latin-1 atom or a 64-bit integer", key_value[0] );
                    }
                    {
                        ERL_NIF_TERM ignored;
                        if (  !map_key_canonical(env, key_bin, encoder_data->utf8_binaries, &canon)
                           || enif_get_map_value(env, seen, canon, &ignored)
                           || !enif_make_map_put(env, seen, canon, key_value[0], &seen) ) {
                            return parse_error( sereal_constants, env,
                                                "Map keys clash once written as strings", key_value[0] );
                        }
                    }

                    /* add `value`, then `key` to the input stack */
                    input = enif_make_list_cell(env, key_value[1], input);
                    input = enif_make_list_cell(env, key_bin, input);
                }
            }
            break;

            default:
               return PARSE_ERROR( "Unknown type to encode" ); 
        }
    }

done:
    return encoder_finalize(sereal_constants, env, encoder_data);
}

/* Copy n Latin-1 bytes into a new binary as UTF-8. */
static int latin1_to_utf8(ErlNifEnv *env, const unsigned char *p, size_t n, ERL_NIF_TERM *out) {
    size_t i, len = n;
    unsigned char *o;

    for (i = 0; i < n; i++)
        if (p[i] >= 0x80)
            len++;
    o = enif_make_new_binary(env, len, out);
    if (o == NULL)
        return 0;
    for (i = 0; i < n; i++) {
        if (p[i] < 0x80) {
            *o++ = p[i];
        } else {
            *o++ = 0xC0 | (p[i] >> 6);
            *o++ = 0x80 | (p[i] & 0x3F);
        }
    }
    return 1;
}

/* Hash keys must be strings: Perl rejects anything else. Turn an Erlang
 * map key into a binary as Perl would stringify it: binaries stay as they
 * are, atoms (true, false and undefined included) become their names and
 * integers their decimal text. Anything else cannot be a key.
 *
 * With utf8 set, the writer guesses that a binary holding valid UTF-8 is
 * text. An atom name is Latin-1 text, so it is converted to UTF-8 first;
 * its raw bytes could otherwise read as different characters, the
 * two-character 'Ã©' as the one-character key "é". */
static int map_key_to_binary(ErlNifEnv *env, ERL_NIF_TERM key, int utf8, ERL_NIF_TERM *out) {
    char text[256];
    unsigned len;
    ErlNifSInt64 i64;
    ErlNifUInt64 u64;
    int n;
    unsigned char *bytes;

    if (enif_is_binary(env, key)) {
        *out = key;
        return 1;
    }
    if (enif_is_atom(env, key)) {
        if (  !enif_get_atom_length(env, key, &len, ERL_NIF_LATIN1)
           || len >= sizeof(text)
           || !enif_get_atom(env, key, text, sizeof(text), ERL_NIF_LATIN1) )
            return 0;
        if (utf8)
            return latin1_to_utf8(env, (const unsigned char *)text, len, out);
        n = (int)len;
    } else if (enif_get_int64(env, key, &i64)) {
        n = snprintf(text, sizeof(text), "%lld", (long long)i64);
    } else if (enif_get_uint64(env, key, &u64)) {
        n = snprintf(text, sizeof(text), "%llu", (unsigned long long)u64);
    } else {
        return 0;
    }
    bytes = enif_make_new_binary(env, (size_t)n, out);
    if (bytes == NULL)
        return 0;
    memcpy(bytes, text, (size_t)n);
    return 1;
}

/* The key as the characters Perl will see, for spotting keys that clash.
 * Without utf8 every key is written as bytes, so the bytes are the key.
 * With it, a key that is valid UTF-8 is written as UTF-8 text and any other
 * as Latin-1 bytes, so <<233>> and <<"é"/utf8>> are the same key to Perl:
 * compare both in UTF-8. */
static int map_key_canonical(ErlNifEnv *env, ERL_NIF_TERM key_bin, int utf8, ERL_NIF_TERM *out) {
    ErlNifBinary bin;

    if (!utf8) {
        *out = key_bin;
        return 1;
    }
    if (!enif_inspect_binary(env, key_bin, &bin))
        return 0;
    if (is_utf8_text(bin.data, bin.size)) {
        *out = key_bin;
        return 1;
    }
    return latin1_to_utf8(env, bin.data, bin.size, out);
}

static ERL_NIF_TERM encoder_finalize(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData *encoder_data) {

    debug_print("Finalizing encoder\n");

    ERL_NIF_TERM error;

    if (encoder_data->zlib_level != -1) {
        debug_print("Compressing as zlib level: %d\n", encoder_data->zlib_level);

        int uncompressed_length = encoder_data->index;

        if ( (error = zlib_compress(sereal_constants, env, encoder_data)) ) {
            return error;
        }

        encode_varint(encoder_data->index);
        prepend(encoder_data, buffer, varint_len);

        encode_varint(uncompressed_length);
        prepend(encoder_data, buffer, varint_len);

    } else if ( encoder_data->snappy_level != -1 ) {
        debug_print("Compressing as snappy level: %d\n", encoder_data->snappy_level);

        if ( (error = snappy_compress(sereal_constants, env, encoder_data)) ) {
            return error;
        }

        encode_varint(encoder_data->index);
        prepend(encoder_data, buffer, varint_len);

    } else if ( encoder_data->zstd_level != -1 ) {

        if ( (error = zstd_compress(sereal_constants, env, encoder_data)) ) {
            return error;
        }

        /* <compressed length varint> <frame declaring its content size> */
        encode_varint(encoder_data->index);
        prepend(encoder_data, buffer, varint_len);
    }

    debug_print("Writing header\n");
    write_header(env, encoder_data);

    if ( encoder_data->checksum_mode >= 0 && (error = add_checksum(sereal_constants, env, encoder_data)) ) {
        return error;
    }

    ERL_NIF_TERM binary = enif_make_binary(env, &encoder_data->buffer);
    encoder_data->owns_buffer = 0;
    ERL_NIF_TERM result = enif_make_sub_binary(env, binary, 0, encoder_data->index);

    return result;
}


static int get_type(ErlNifEnv *env, SerealConstants *sereal_constants, ERL_NIF_TERM input){

    int result = -1;

    if (enif_is_number(env, input)) {

        double d;
        ErlNifSInt64 number;

        if (enif_get_int64(env, input, &number)){ 

            if (number < 0) {
                result = number < -16 ? ZIGZAG : SMALL_NEG; 

            } else {
                result = number <= 15 ? SMALL_POS : VARINT;
            }

        } else if (enif_get_uint64(env, input, (ErlNifUInt64*) &number)){
            /* above INT64_MAX: still fits the unsigned VARINT */
            result = VARINT;

        } else if (enif_get_double(env, input, &d)){
            result = DOUBLE;
        }
    
    } else if (enif_is_atom(env, input)){

        if (  !enif_compare(input, sereal_constants->atom_true)
           || !enif_compare(input, sereal_constants->atom_false)) {

            result = BOOLEAN;

        } else if ( !enif_compare(input, sereal_constants->atom_undefined) ) {
            result = UNDEF;

        } else {
            result = ATOM;
        }

    } else if (enif_is_binary(env, input)){
       result = BINARY; 

    } else if (enif_is_list(env, input)){
        result = LIST;

#if SEREAL_MAP_SUPPORT
    } else if (enif_is_map(env, input)){
        return MAP;
#endif 

    } else if (enif_is_tuple(env, input)){
        const ERL_NIF_TERM* tuple;
        unsigned length = 0;

        enif_get_tuple(env, input, &length, &tuple);

        if (length == 1) {
            ERL_NIF_TERM first = tuple[0];

            result = enif_is_list(env, first)  
                   ? TUPLE_MAP
                   : TUPLE;
            
        } else {
            result = TUPLE;
        }
    }

    return result;
}

static inline size_t _max(size_t a, size_t b) {
    return (size_t []){a,b}[a < b];
}

static void ensure_size(EncoderData* encoder_data, size_t size) {
    if (encoder_data->buffer.size < size) {
        debug_print("Reallocating binary\n");

        /* useful for the case when buffer.size << 1 gets negative */
        size_t length = _max(encoder_data->buffer.size << 1, size);
        enif_realloc_binary(&encoder_data->buffer, length);
    }
}

static void write_byte(EncoderData* encoder_data, unsigned char c) {
    ensure_size(encoder_data, encoder_data->index + 1);
    encoder_data->buffer.data[encoder_data->index++] = c;
}

static void write_n_bytes(EncoderData* encoder_data, char *cs, int len) {
    ensure_size(encoder_data, encoder_data->index + len);

    int i;
    for ( i = 0; i < len; i++ ) {
        write_byte(encoder_data, cs[i]);
    }
}

static ERL_NIF_TERM parse_options(ErlNifEnv *env, SerealConstants *sereal_constants, EncoderData* encoder_data, ERL_NIF_TERM options){

    debug_print("Starting...\n");

    int length;

    if ( !enif_get_list_length(env, options, &length) ) {
        return parse_error( sereal_constants,
                            env, 
                            "Failed to get options list length",
                            options );
    }

    debug_print("Parsing options, %d of options\n", length);

    ERL_NIF_TERM head;
    ERL_NIF_TERM tail = options;

    int i;
    for ( i = 0; i < length; i++ ) {

        debug_print("Extracting head\n");
        if ( !enif_get_list_cell(env, tail, &head, &tail) ) {
             return parse_error ( sereal_constants, 
                                 env, 
                                 "Failed to extract next option",
                                 tail );
        }

        debug_print("Reading next option tuple\n");

        int arity;
        const ERL_NIF_TERM *option;

        /* an empty tuple has no name to read */
        if ( !enif_get_tuple(env, head, &arity, &option) || arity < 1 ) {
            return parse_error( sereal_constants, 
                                env,
                                "Options should be in tuple format",
                                head );
        }

        if ( !enif_compare(option[0], sereal_constants->atom_zlib) ) {

            int level = 0;
            if (  arity == 2 && enif_get_int(env, option[1], &level) 
               && level >= 0 && level <= 9 ) {

                encoder_data->zlib_level = level;

            } else {
                return make_error( sereal_constants, 
                                   env, 
                                   "Compression level should be an integer between 0 and 9" );
            }

        } else if ( arity == 2 && enif_is_identical(option[0], enif_make_atom(env, "protocol")) ) {

            int version;
            if ( !enif_get_int(env, option[1], &version) || version < 3 || version > 7 ) {
                return make_error( sereal_constants, env, "protocol should be an integer from 3 to 7" );
            }
            encoder_data->version = version;

        } else if ( enif_is_identical(option[0], enif_make_atom(env, "zstd")) ) {

            int level = ZSTD_CLEVEL_DEFAULT;
            if ( arity == 2 && !(enif_get_int(env, option[1], &level) && level >= 1 && level <= ZSTD_maxCLevel()) ) {
                return make_error( sereal_constants, env, "Zstd level should be an integer between 1 and 22" );
            }
            if ( arity > 2 ) {
                return make_error( sereal_constants, env, "Zstd takes at most a level" );
            }
            encoder_data->zstd_level = level;

        } else if ( arity == 2 && enif_is_identical(option[0], enif_make_atom(env, "checksum_key")) ) {

            ErlNifBinary key;
            if ( !enif_inspect_binary(env, option[1], &key) || key.size != 16 ) {
                return make_error( sereal_constants, env, "checksum_key must be a 16-byte binary (see sereal:prepare_checksum_key/1)" );
            }
            memcpy(encoder_data->checksum_key, key.data, 16);
            encoder_data->has_checksum_key = 1;
            if ( encoder_data->checksum_mode < 0 )
                encoder_data->checksum_mode = 2;    /* v3, Perl's default */

        } else if ( arity == 2 && enif_is_identical(option[0], enif_make_atom(env, "checksum_mode")) ) {

            /* v1: SipHash-2-4-64, v2: SipHash-2-4-128, v3: SipHash-3-6-128 */
            int mode;
            if      ( enif_is_identical(option[1], enif_make_atom(env, "v1")) ) mode = 0;
            else if ( enif_is_identical(option[1], enif_make_atom(env, "v2")) ) mode = 1;
            else if ( enif_is_identical(option[1], enif_make_atom(env, "v3")) ) mode = 2;
            else if ( enif_get_int(env, option[1], &mode) && mode >= 1 && mode <= 3 ) mode -= 1;
            else {
                return make_error( sereal_constants, env, "checksum_mode should be v1, v2 or v3" );
            }
            encoder_data->checksum_mode = mode;

        } else if ( arity == 1 && enif_is_identical(option[0], enif_make_atom(env, "utf8_binaries")) ) {

            encoder_data->utf8_binaries = 1;

        } else if ( !enif_compare(option[0], sereal_constants->atom_snappy) ) {

            if(arity == 1) {
                encoder_data->snappy_level = 1;

            } else {
                return make_error( sereal_constants, 
                                   env,
                                   "Snappy should have no options" );
            }

        } else {
            debug_print("Unsupported option\n");
            return parse_error ( sereal_constants,
                                 env, 
                                 "Unsupported option",
                                 option[0] );

        }


    }

    if ( (encoder_data->zlib_level != -1) + (encoder_data->snappy_level != -1) + (encoder_data->zstd_level != -1) > 1 ) {
        return make_error( sereal_constants, env, "Choose only one of zlib, snappy and zstd" );
    }
    if ( encoder_data->zstd_level != -1 && encoder_data->version < 4 ) {
        return make_error( sereal_constants, env, "Zstd needs {protocol, 4} or later" );
    }
    if ( encoder_data->checksum_mode >= 0 && !encoder_data->has_checksum_key ) {
        return make_error( sereal_constants, env, "checksum_mode needs a checksum_key" );
    }
    if ( encoder_data->has_checksum_key && encoder_data->version < 6 ) {
        return make_error( sereal_constants, env, "Checksums need {protocol, 6} or later" );
    }

    return 0;
}

static void prepend(EncoderData *encoder_data, char* buffer, int len) {

    ensure_size(encoder_data, encoder_data->index + len);

    /* move data to the tail */
    int i;
    for ( i = encoder_data->index - 1; i >= 0; i-- ) {
        encoder_data->buffer.data[i + len] = encoder_data->buffer.data[i];
    } 

    memcpy(encoder_data->buffer.data, buffer, len);
    encoder_data->index += len;
}

static void write_header(ErlNifEnv* env, EncoderData* encoder_data) {

    debug_print("Writing header\n");

    int HEADER_SIZE = SRL_MAGIC_STRLEN 
                    + 1 /* protocol version */  
                    + 1 /* optional suffix size */; 

    debug_print("Writing magic string\n");

    int i;
    for (i = 0; i < SRL_MAGIC_STRLEN; i++ ) {
        buffer[i] = SRL_MAGIC_STRING_HIGHBIT[i];
    }
    
    debug_print("Writing protocol version\n");
    buffer[4] = encoder_data->version;

    if ( encoder_data->zlib_level != -1 ) {
        buffer[4] |= SRL_PROTOCOL_ENCODING_ZLIB;

    } else if ( encoder_data->snappy_level != -1 ) {
        buffer[4] |= SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL;

    } else if ( encoder_data->zstd_level != -1 ) {
        buffer[4] |= SRL_PROTOCOL_ENCODING_ZSTD;
    }

    if ( encoder_data->checksum_mode >= 0 ) {
        buffer[4] |= SRL_PROTOCOL_ENCODING_CHECKSUM;
    }

    /* optional suffix size */
    buffer[5] = 0;

    prepend(encoder_data, buffer, HEADER_SIZE);
}

/* The buffer goes to the result on success; a failed or abandoned encode
 * still holds it when the garbage collector frees the resource. */
void encoder_destroy(ErlNifEnv* env, void* obj) {
    EncoderData *encoder_data = (EncoderData *)obj;
    if (encoder_data->owns_buffer) {
        enif_release_binary(&encoder_data->buffer);
        encoder_data->owns_buffer = 0;
    }
}

static void encode_varint(ErlNifUInt64 intValue) {

    int index = 0;
    while (intValue > 0x7F) {
        unsigned char b = (intValue & 0x7F) | 0x80;
        buffer[index++] = b;
        intValue >>= 7;
    }

    buffer[index++] = intValue;
    varint_len = index;
}

static ERL_NIF_TERM zlib_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data) {

    debug_print("Zlib compression\n");

    ErlNifBinary compressed; 
    if ( !enif_alloc_binary(compressBound(encoder_data->index), &compressed) ) {
        return make_error(sereal_constants, env, "Allocation of compressed buffer failed");
    }

    int status;
    mz_ulong length = compressed.size;
    if ( MZ_OK != (status = compress2( compressed.data, 
                                       &length, 
                                       encoder_data->buffer.data, 
                                       encoder_data->index, 
                                       encoder_data->zlib_level )) ) {
        
        enif_release_binary(&compressed);
        return make_error( sereal_constants,
                           env,
                           mz_error(status) );
    }

    enif_release_binary(&encoder_data->buffer);

    encoder_data->buffer = compressed;
    encoder_data->index  = length;

    debug_print("Compressed length: %lu\n", (unsigned long) length);

    return 0;
}

static ERL_NIF_TERM snappy_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data) {

    debug_print("Snappy compression\n");

    ErlNifBinary compressed; 

    if ( !enif_alloc_binary(csnappy_max_compressed_length(encoder_data->index), &compressed) ) {
        return make_error(sereal_constants, env, "Allocation of compressed buffer failed");
    }

    int length = compressed.size;
    csnappy_compress( encoder_data->buffer.data, 
                      encoder_data->index, 
                      compressed.data, 
                      &length, 
                      buffer, 
                      12 /* buffer size=2^12 */);

    enif_release_binary(&encoder_data->buffer);

    encoder_data->buffer = compressed;
    encoder_data->index  = length;

    debug_print("Compressed length: %lu\n", (unsigned long) length);

    return 0;
}

static ERL_NIF_TERM zstd_compress(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data) {

    ErlNifBinary compressed;
    if ( !enif_alloc_binary(ZSTD_compressBound(encoder_data->index), &compressed) ) {
        return make_error(sereal_constants, env, "Allocation of compressed buffer failed");
    }

    /* ZSTD_compress writes the content size into the frame header, which
     * Sereal readers require */
    size_t length = ZSTD_compress( compressed.data, compressed.size,
                                   encoder_data->buffer.data, encoder_data->index,
                                   encoder_data->zstd_level );
    if ( ZSTD_isError(length) ) {
        enif_release_binary(&compressed);
        return make_error(sereal_constants, env, "Zstd compression failed");
    }

    enif_release_binary(&encoder_data->buffer);

    encoder_data->buffer = compressed;
    encoder_data->index  = length;

    return 0;
}

/* Wrap the finished document in the v6+ keyed checksum envelope:
 *   <header> <TYPE-U8> <TAG-LENGTH-VARINT> <TAG> <PAYLOAD-LENGTH-VARINT> <PAYLOAD>
 * where the payload is everything after the header. The SipHash input is
 * the packet up to the tag, then the payload length varint and the payload. */
static ERL_NIF_TERM add_checksum(SerealConstants *sereal_constants, ErlNifEnv *env, EncoderData* encoder_data) {

    const size_t header_len  = SRL_MAGIC_STRLEN + 1 + 1;   /* empty header suffix */
    const size_t payload_len = encoder_data->index - header_len;
    const size_t tag_len     = encoder_data->checksum_mode == 0 ? 8 : 16;

    encode_varint(payload_len);
    unsigned char plen[16];
    const size_t plen_len = varint_len;
    memcpy(plen, buffer, plen_len);

    ErlNifBinary out;
    const size_t prefix_len = header_len + 2;                /* type and tag length bytes */
    if ( !enif_alloc_binary(prefix_len + tag_len + plen_len + payload_len, &out) ) {
        return make_error(sereal_constants, env, "Allocation of checksummed output failed");
    }

    unsigned char *o = out.data;
    memcpy(o, encoder_data->buffer.data, header_len);
    o[header_len]     = (unsigned char) encoder_data->checksum_mode;
    o[header_len + 1] = (unsigned char) tag_len;
    unsigned char *tag  = o + prefix_len;
    unsigned char *rest = tag + tag_len;
    memcpy(rest, plen, plen_len);
    memcpy(rest + plen_len, encoder_data->buffer.data + header_len, payload_len);

    srl_siphash_ctx sip;
    srl_siphash_init(&sip, encoder_data->checksum_key, (U8) encoder_data->checksum_mode);
    srl_siphash_update(&sip, o, prefix_len);
    srl_siphash_update(&sip, rest, plen_len + payload_len);
    if ( tag_len == 16 ) {
        srl_siphash_final128(&sip, tag);
    } else {
        srl_u64 digest = srl_siphash_final64(&sip);
        size_t i;
        for ( i = 0; i < 8; i++ )
            tag[i] = (unsigned char) (digest >> (8 * i));
    }

    enif_release_binary(&encoder_data->buffer);
    encoder_data->buffer = out;
    encoder_data->index  = out.size;

    return 0;
}

static int init_encoder_data(EncoderData* encoder_data){

    if ( !enif_alloc_binary(BUF_SIZE, &encoder_data->buffer) ) {
        return 0;
    }
    encoder_data->owns_buffer = 1;

    encoder_data->index   = 0;
    encoder_data->options = 0;
    encoder_data->zlib_level = encoder_data->snappy_level = -1;
    encoder_data->zstd_level = -1;
    encoder_data->checksum_mode = -1;
    encoder_data->has_checksum_key = 0;
    encoder_data->version = SRL_ERLANG_PROTOCOL_VERSION;
    encoder_data->utf8_binaries = 0;
    encoder_data->bytes_per_iteration = DEFAULT_BYTES_PER_ITERATION;

    return 1;
}


