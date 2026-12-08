
#include <assert.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "erl_nif.h"
#include "decoder.h"
#include "srl_protocol.h"
#include "utils.h"

#include "snappy/csnappy_decompress.c"
#include "miniz.h"
#include "zstd/zstd.h"

#include "float128.h"

/* srl_siphash.h is written against Perl's headers */
#include <stdint.h>
#define U64TYPE uint64_t
#define SRL_STATIC_INLINE static inline
#include "srl_siphash.h"
#include <math.h>
#include <limits.h>

#define STACK_SIZE_INCR 64
#define NUM_BUF_LEN 32

#define DECODE_ARRAYREF_TO_LIST 1

/* checksum policies, with the names Perl, Go and Java share */
enum {
    CHECKSUM_VERIFY_IF_AVAILABLE,   /* verify with a key, else decode unauthenticated */
    CHECKSUM_DIE,                   /* a protected document must verify */
    CHECKSUM_REQUIRE_KEY,           /* as die, and refuse unprotected documents */
    CHECKSUM_IGNORE                 /* check the envelope framing only */
};

#if WINDOWS || WIN32
#define snprintf  _snprintf
#endif

#define IS_SRL_HDR_ARRAYREF(tag) (((tag) & SRL_HDR_ARRAYREF) == SRL_HDR_ARRAYREF)
#define IS_SRL_HDR_HASHREF(tag) (((tag) & SRL_HDR_HASHREF) == SRL_HDR_HASHREF)
#define IS_SRL_HDR_SHORT_BINARY(tag) (((tag) & SRL_HDR_SHORT_BINARY_LOW) == SRL_HDR_SHORT_BINARY_LOW)
#define SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag) ((tag) & SRL_MASK_SHORT_BINARY_LEN)

enum {

    ST_DONE,
    ST_VALUE,
    ST_INVALID,

    ST_ARRAY_CLOSE,
    ST_HASH_PAIR,
    ST_HASH_CLOSE,

    ST_JUMP,
    ST_JUMP_FROM_ZERO,

    ST_TRACK,

    /* wrap the two values just decoded in a tagged tuple */
    ST_WRAP_OBJECT,
    ST_WRAP_FROZEN,
    ST_WRAP_REGEXP

} SrlState;

typedef struct {
    ErlNifEnv*   env;
    SerealConstants*   atoms;

    ERL_NIF_TERM input;
    ErlNifBinary bin;


    char*        buffer;
    int          pos;
    int          len;

    char*        status_stask_data;
    int          status_stack_size;
    int          status_stack_failed; /* a push could not grow the stack */
    int          status_stack_top;

    int*         ref_stack_data;
    int          ref_stack_size;
    int          ref_stack_top;

    int          header_parsed;
    int          body_pos;
    int          version;      /* protocol version of the document */

    int          decl_done;    /* v7 declarations read and value_start set */
    int          value_start;  /* body offset of the first value; offsets may not point before it */
    int          jump_depth;   /* COPY/OBJECTV jumps not yet returned from */

    int           checksum_policy;
    int           checksum_min_mode;   /* require_v2/v3: weakest mode accepted, 1-3 */
    int           has_checksum_key;
    unsigned char checksum_key[16];

    size_t       bytes_per_iter;
    int          options;

} Decoder;

// -------------------------------------------------------

ErlNifUInt64 srl_read_varint_int64_nocheck(Decoder *d);
ERL_NIF_TERM dec_error(Decoder* d, const char* atom);

/* read a varint in the main loop, or fail the decode */
#define READ_VARINT_OR_FAIL(dst)                                            \
    do { ErlNifUInt64 v_;                                                   \
         if (!read_varint(decoder, &v_)) {                                  \
             result = dec_error(decoder, "Truncated or overlong varint");   \
             goto done;                                                     \
         }                                                                  \
         (dst) = v_; } while (0)

/* fail unless n more bytes remain */
#define REQUIRE_BYTES(n, what)                                              \
    do { if ((ErlNifUInt64) (n) > (ErlNifUInt64) (decoder->len - decoder->pos)) { \
             result = dec_error(decoder, what " overruns the document");    \
             goto done;                                                     \
         } } while (0)

#define REQUIRE_VERSION(v, name)                                                \
    do { if (decoder->version < (v)) {                                          \
        result = dec_error(decoder, name " needs a newer Sereal protocol");  \
        goto done;                                                              \
    } } while (0)

static int host_is_le(void) {
    const uint16_t one = 1;
    return *(const unsigned char *) &one == 1;
}

/* Copy n bytes of a number from the buffer: v7 fixes little endian, earlier
 * versions use the writer's order, assumed to be ours. */
static void read_ordered(Decoder *d, void *out, int n) {
    unsigned char *o = out;
    int i;
    if (d->version >= 7 && !host_is_le())
        for (i = 0; i < n; i++) o[i] = d->buffer[d->pos + n - 1 - i];
    else
        memcpy(out, d->buffer + d->pos, n);
    d->pos += n;
}

/* Erlang floats are finite: map the rest to atoms */
static ERL_NIF_TERM make_float(Decoder *d, double v) {
    if (isnan(v))
        return enif_make_atom(d->env, "nan");
    if (isinf(v))
        return enif_make_atom(d->env, v > 0 ? "infinity" : "neg_infinity");
    return enif_make_double(d->env, v);
}

/* bounds-checked varint; 0 on truncation or overflow */
static int read_varint(Decoder *d, ErlNifUInt64 *out) {
    ErlNifUInt64 r = 0;
    unsigned shift = 0;
    while (d->pos < d->len) {
        unsigned char b = d->buffer[d->pos++];
        if (shift == 63 && b > 1)
            return 0;
        r |= (ErlNifUInt64) (b & 0x7f) << shift;
        if (!(b & 0x80)) {
            *out = r;
            return 1;
        }
        shift += 7;
        if (shift > 63)
            return 0;
    }
    return 0;
}

/* The v7 declaration prefix: EXTEND DECLARE records before the first value.
 * Only the LONG_DOUBLE kind exists; it is checked and skipped, since a
 * LONG_DOUBLE value is refused anyway. */
static const char *read_declarations(Decoder *d) {
    int seen = 0;
    while (d->pos + 1 < d->len
           && d->buffer[d->pos] == SRL_HDR_EXTEND && d->buffer[d->pos + 1] == SRL_EXT_DECLARE) {
        ErlNifUInt64 len, kind;
        d->pos += 2;
        if (!read_varint(d, &len) || len > (ErlNifUInt64) (d->len - d->pos))
            return "Truncated Sereal declaration";
        int end = d->pos + (int) len;
        if (!read_varint(d, &kind) || d->pos > end)
            return "Invalid Sereal declaration";
        if (kind != 1)
            return "Unknown Sereal declaration kind";
        if (seen++)
            return "Duplicate LONG_DOUBLE declaration";
        if (end - d->pos != 2)
            return "Invalid LONG_DOUBLE declaration length";
        unsigned char format = d->buffer[d->pos] & 0x7f, size = d->buffer[d->pos + 1];
        if (format < 1 || format > 4 || size == 0)
            return "Unsupported LONG_DOUBLE declaration";
        d->pos = end;
    }
    d->decl_done = 1;
    d->value_start = d->pos - d->body_pos;
    return NULL;
}

/* The keyed checksum envelope (protocol v6+), read right after the header
 * suffix and verified before any framing is interpreted:
 *   <TYPE-U8> <TAG-LENGTH-VARINT> <TAG> <PAYLOAD-LENGTH-VARINT> <PAYLOAD>
 * The SipHash input is the packet up to the tag, then the payload length
 * varint and the payload. */
static const char *read_checksum_envelope(Decoder *d) {
    if (d->pos >= d->len)
        return "Truncated Sereal checksum envelope";
    unsigned char type = d->buffer[d->pos++];
    size_t expected = type == 0 ? 8 : type <= 2 ? 16 : 0;
    ErlNifUInt64 tag_len, payload_len;
    if (!read_varint(d, &tag_len) || tag_len > (ErlNifUInt64) (d->len - d->pos))
        return "Sereal checksum length exceeds the available input";
    if (expected && tag_len != expected)
        return "Invalid checksum length for its checksum type";
    const unsigned char *tag = d->buffer + d->pos;
    size_t prefix_len = d->pos;
    d->pos += (int) tag_len;
    int plen_start = d->pos;
    if (!read_varint(d, &payload_len))
        return "Truncated checksummed payload length";
    /* the payload must be exactly the rest of the document */
    if (payload_len != (ErlNifUInt64) (d->len - d->pos))
        return "Checksummed payload length does not match the document";

    int strict = d->checksum_policy == CHECKSUM_DIE || d->checksum_policy == CHECKSUM_REQUIRE_KEY;
    int have_key = expected && d->has_checksum_key;
    if (strict && !expected)
        return "Unsupported Sereal checksum type";
    /* checksum type 0-2 is mode v1-v3 */
    if (d->checksum_policy == CHECKSUM_REQUIRE_KEY && type + 1 < d->checksum_min_mode)
        return "Sereal checksum mode is weaker than checksum_policy requires";
    if (strict && !have_key)
        return "Checksummed Sereal document requires a checksum_key";
    if (!have_key || d->checksum_policy == CHECKSUM_IGNORE)
        return NULL;

    srl_siphash_ctx sip;
    unsigned char actual[16];
    unsigned char mismatch = 0;
    size_t i;
    srl_siphash_init(&sip, d->checksum_key, type);
    srl_siphash_update(&sip, d->buffer, prefix_len);
    srl_siphash_update(&sip, d->buffer + plen_start, (size_t) (d->len - plen_start));
    if (expected == 16) {
        srl_siphash_final128(&sip, actual);
    } else {
        srl_u64 digest = srl_siphash_final64(&sip);
        for (i = 0; i < 8; i++)
            actual[i] = (unsigned char) (digest >> (8 * i));
    }
    for (i = 0; i < expected; i++)
        mismatch |= actual[i] ^ tag[i];
    return mismatch ? "Sereal packet checksum verification failed" : NULL;
}

/* prepare_checksum_key(Key, OptKey): the 16-byte key Perl's
 * prepare_checksum_key, Go and Java derive from arbitrary secrets */
static ERL_NIF_TERM prepare_checksum_key(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[]) {
    ErlNifBinary key, opt, out;
    if (argc != 2 || !enif_inspect_iolist_as_binary(env, argv[0], &key)
                  || !enif_inspect_iolist_as_binary(env, argv[1], &opt)
                  || !enif_alloc_binary(16, &out))
        return enif_make_badarg(env);
    srl_siphash_prepare_key(key.data, key.size, opt.data, opt.size, out.data);
    return enif_make_binary(env, &out);
}

static void put_utf8(unsigned char *o, int *n, ErlNifUInt64 v) {
    if (v < 0x80) { o[(*n)++] = v; }
    else if (v < 0x800) { o[(*n)++] = 0xC0 | (v >> 6); o[(*n)++] = 0x80 | (v & 0x3F); }
    else if (v < 0x10000) { o[(*n)++] = 0xE0 | (v >> 12); o[(*n)++] = 0x80 | ((v >> 6) & 0x3F); o[(*n)++] = 0x80 | (v & 0x3F); }
    else { o[(*n)++] = 0xF0 | (v >> 18); o[(*n)++] = 0x80 | ((v >> 12) & 0x3F);
           o[(*n)++] = 0x80 | ((v >> 6) & 0x3F); o[(*n)++] = 0x80 | (v & 0x3F); }
}

/* A Perl v-string (EXTEND 0x26/0x27 <len><spelling>), such as "v1.22.333".
 * The result is its string value: one character per component, as a binary
 * (UTF-8 for the UTF8 form). The ID must agree with the components. */
static const char *read_vstring(Decoder *d, unsigned char ext, ERL_NIF_TERM *val) {
    ErlNifUInt64 len;
    if (!read_varint(d, &len) || len == 0 || len > (ErlNifUInt64) (d->len - d->pos))
        return "Invalid v-string length";
    const unsigned char *p = d->buffer + d->pos;
    ErlNifBinary out;
    /* each component is at least one digit plus a dot and gives at most 4 bytes */
    if (!enif_alloc_binary(2 * len + 4, &out))
        return "Allocation failed";
    int n = 0, wide = 0;
    ErlNifUInt64 i = 0;
    if (p[0] == 'v')
        i++;
    for (;;) {
        if (i > 0 && p[i - 1] == '.' && !(i < len && p[i] >= '0' && p[i] <= '9'))
            goto bad;
        ErlNifUInt64 v = 0;
        for (; i < len && ((p[i] >= '0' && p[i] <= '9') || p[i] == '_'); i++)
            if (p[i] != '_')
                v = v * 10 + (p[i] - '0');
        if (v > 127)
            wide = 1;
        if (ext == SRL_EXT_VSTRING_UTF8) {
            if (v > 0x10FFFF || (v >= 0xD800 && v <= 0xDFFF))
                goto bad;
            put_utf8(out.data, &n, v);
        } else {
            out.data[n++] = (unsigned char) (v & 0x7f);
        }
        if (i == len)
            break;
        if (p[i] != '.')
            goto bad;
        i++;
    }
    if (wide != (ext == SRL_EXT_VSTRING_UTF8))
        goto bad;
    d->pos += len;
    enif_realloc_binary(&out, n);
    *val = enif_make_binary(d->env, &out);
    return NULL;
bad:
    enif_release_binary(&out);
    return "Invalid v-string";
}

// -------------------------------------------------------


static int
load(ErlNifEnv* env, void** priv, ERL_NIF_TERM info)
{
    SerealConstants* st = enif_alloc(sizeof(SerealConstants));
    if(st == NULL) {
        // no diagnostics?
        return 1;
    }

    init_sereal_constants(env, st);

    st->resource_decoder = enif_open_resource_type (
                                env,
                                NULL,
                                "decoder",
                                decoder_destroy,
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
    {"nif_decoder_init",    2, decoder_init},
    {"nif_decoder_iterate", 5, decoder_iterate},
    {"nif_prepare_checksum_key", 2, prepare_checksum_key}
};

ERL_NIF_INIT(decoder, funcs, &load, &reload, &upgrade, &unload);


Decoder*
decoder_new(ErlNifEnv* env)
{
    SerealConstants* st = (SerealConstants*) enif_priv_data(env);

    Decoder* result = enif_alloc_resource(st->resource_decoder, sizeof(Decoder));

    if(result == NULL) {
        return NULL;
    }

    result->header_parsed = 0;
    result->version = 0;
    result->decl_done = 0;
    result->value_start = 0;
    result->jump_depth = 0;
    result->checksum_policy = CHECKSUM_VERIFY_IF_AVAILABLE;
    result->checksum_min_mode = 1;
    result->has_checksum_key = 0;
    result->atoms = st;

    result->bytes_per_iter = 4096;

    result->pos = -1;
    result->len = -1;
    result->buffer = NULL;

    // status stack
    result->status_stask_data = (char*) enif_alloc(STACK_SIZE_INCR * sizeof(char));

    if(result->status_stask_data == NULL){
        dec_error(result, "Stack allocation failed");
        return NULL;
    }

    result->status_stack_size = STACK_SIZE_INCR;
    result->status_stack_failed = 0;
    result->status_stack_top = 0;
    result->options = 0;

    memset(result->status_stask_data, ST_INVALID, result->status_stack_size);

    result->status_stask_data[0] = ST_DONE;
    result->status_stack_top++;

    result->status_stask_data[1] = ST_VALUE;
    result->status_stack_top++;


    // references stack

    result->ref_stack_data = (int*) enif_alloc(STACK_SIZE_INCR * sizeof(int));

    if(result->ref_stack_data == NULL){
        dec_error(result, "Stack allocation failed");
        return NULL;
    }

    result->ref_stack_size = STACK_SIZE_INCR;
    result->ref_stack_top = 0;

    return result;
}

void
dec_init(Decoder* decoder, ErlNifEnv* env, ERL_NIF_TERM input, ErlNifBinary* bin)
{
    decoder->env   = env;
    decoder->input = input;

    decoder->buffer = (char*) bin->data;
    decoder->len    = bin->size;

    // pos'd like to be more forceful on this check so that when
    // we run a second iteration of the decoder we are sure
    // that we're using the same binary. Unfortunately, I don't
    // think there's a value to base this assertion on.
    if(decoder->pos < 0) {
        decoder->pos = 0;

    } else {
        assert(decoder->pos <= decoder->len && "mismatched binary lengths");
    }
}

void
decoder_destroy(ErlNifEnv* env, void* obj)
{
    Decoder* decoder = (Decoder*) obj;

    if(decoder->status_stask_data != NULL) {
        enif_free(decoder->status_stask_data);
    }
}

ERL_NIF_TERM
dec_error(Decoder* d, const char* atom)
{
    ERL_NIF_TERM pos = enif_make_int(d->env, d->pos+1);
    ERL_NIF_TERM msg = make_atom(d->env, atom);
    ERL_NIF_TERM ret = enif_make_tuple2(d->env, pos, msg);

    return enif_make_tuple2(d->env, d->atoms->atom_error, ret);
}

char
dec_current(Decoder* d)
{
    char result;

    if(d->status_stack_top > 0){
        result = d->status_stask_data[d->status_stack_top-1];
    
    } else {
        result = 0;
        dec_error(d, "Fetching data from empty stack");
    }

    return result;
}


int
status_stack_top(Decoder* d)
{
    return d->status_stack_top;
}

/* Make room for extra more states. The stack doubles as it grows: an
 * aggregate pushes a state for every element, and growing by a fixed step
 * made filling a large one quadratic, blocking the scheduler for seconds. */
static int
status_stack_reserve(Decoder* d, ErlNifSInt64 extra)
{
    ErlNifSInt64 need = (ErlNifSInt64)d->status_stack_top + extra;
    ErlNifSInt64 new_sz;
    char* tmp;

    if (need <= d->status_stack_size)
        return 1;
    if (need > INT_MAX)
        return 0;
    new_sz = (ErlNifSInt64)d->status_stack_size * 2;
    if (new_sz < need)
        new_sz = need;
    if (new_sz > INT_MAX)
        new_sz = INT_MAX;

    tmp = (char*) enif_realloc(d->status_stask_data, (size_t)new_sz);
    if (tmp == NULL)
        return 0;
    memset(tmp + d->status_stack_size, ST_INVALID, (size_t)(new_sz - d->status_stack_size));
    d->status_stask_data = tmp;
    d->status_stack_size = (int)new_sz;
    return 1;
}

void
status_stack_push(Decoder* d, char val)
{
    if (!status_stack_reserve(d, 1)) {
        /* the decode loop sees this and fails the decode */
        d->status_stack_failed = 1;
        return;
    }

    d->status_stask_data[d->status_stack_top++] = val;
}

void
status_stack_pop(Decoder* decoder, char val)
{
    assert(decoder->status_stask_data[decoder->status_stack_top-1] == val && "Popped invalid state.");

    if(decoder->status_stack_top > 0){
        decoder->status_stask_data[decoder->status_stack_top-1] = ST_INVALID;
        decoder->status_stack_top--;

    } else {
        dec_error(decoder, "Stack is empty");
    }
}



void
ref_stack_push(Decoder* d, int val)
{
    if(d->ref_stack_top >= d->ref_stack_size) {
        int new_sz = d->ref_stack_size + STACK_SIZE_INCR;
        int* tmp = (int*) enif_alloc(new_sz * sizeof(int));

        memcpy(tmp, d->ref_stack_data, d->ref_stack_size * sizeof(int));

        enif_free(d->ref_stack_data);
        
        d->ref_stack_data = tmp;
        d->ref_stack_size = new_sz;
    }

    d->ref_stack_data[d->ref_stack_top++] = val;
}

int
ref_stack_pop(Decoder* d)
{
    int val = 0;
    if (d->ref_stack_top > 0){
        val = d->ref_stack_data[d->ref_stack_top-1];
        d->ref_stack_top--;
    } else {
        dec_error(d, "Stack is empty");
    }
    return val;
}

/* Is a tracked value at body offset `offset` still being decoded? Every
 * ST_TRACK, ST_JUMP and ST_JUMP_FROM_ZERO status frame owns one ref_stack
 * entry, pushed in the same order, so walking both stacks down from the top
 * pairs them up. A REFP to such a value points into a container that holds
 * the REFP: a cycle, which Erlang terms cannot express. */
static int
ref_target_pending(Decoder* d, int offset)
{
    int st = d->status_stack_top;
    int ref = d->ref_stack_top;

    while (st > 0 && ref > 0) {
        char state = d->status_stask_data[--st];
        if (state == ST_TRACK) {
            if (d->ref_stack_data[--ref] == offset)
                return 1;
        }
        else if (state == ST_JUMP || state == ST_JUMP_FROM_ZERO) {
            ref--;
        }
    }
    return 0;
}

ERL_NIF_TERM
make_array(ErlNifEnv* env, ERL_NIF_TERM list)
{
    ERL_NIF_TERM item;

    ERL_NIF_TERM result = enif_make_list(env, 0);
    while(enif_get_list_cell(env, list, &item, &list)) {
        result = enif_make_list_cell(env, item, result);
    }

    return result;
}

ERL_NIF_TERM
decoder_init(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    /* argv[] should contain Data and Options */
    if(argc != 2) {
        return enif_make_badarg(env);
    }

    SerealConstants* st = (SerealConstants*) enif_priv_data(env);

    Decoder* decoder = decoder_new(env);

    if(decoder == NULL) {
        return make_error(st, env, "Internal_error 1");
    }

    ERL_NIF_TERM arguments[] = {
        argv[0],
        enif_make_resource(env, decoder),
        enif_make_list(env, 0),
        enif_make_list(env, 0),
        enif_make_new_map(env)
    };

    enif_release_resource(decoder);

    ERL_NIF_TERM opts = argv[1];
    if(!enif_is_list(env, opts)) {
        return enif_make_badarg(env);
    }

    // TODO: add support for other options:
    // refuse_snappy, refuse_objects, no_bless_objects, 
    // validate_utf8(?), max_num_hash_entries, incremental(?), use_undef 
    int arity;
    const ERL_NIF_TERM* tuple;

    ERL_NIF_TERM option;
    while (enif_get_list_cell(env, opts, &option, &opts)) {
        
        /* an empty tuple has no name to read */
        if(!enif_get_tuple(env, option, &arity, &tuple) || arity < 1) {
            return parse_error( st, env, "Options should be tuple", option );
        }

        if( !enif_compare(tuple[0], st->atom_bytes_per_iter) ) {
            unsigned bytes_per_iter;
            if ( arity == 2 && enif_get_uint(env, tuple[1], &bytes_per_iter) ) {
                decoder->bytes_per_iter = bytes_per_iter;

            } else{
                return parse_error( st, env, "Bytes per iteration should be a number value", option );
            }

        } else if ( !enif_compare(tuple[0] , st->atom_arrayref_to_list) ) {
            decoder->options |= DECODE_ARRAYREF_TO_LIST;

        } else if ( arity == 2 && enif_is_identical(tuple[0], enif_make_atom(env, "checksum_key")) ) {
            ErlNifBinary key;
            if (!enif_inspect_binary(env, tuple[1], &key) || key.size != 16) {
                return parse_error( st, env, "checksum_key must be a 16-byte binary (see sereal:prepare_checksum_key/1)", option );
            }
            memcpy(decoder->checksum_key, key.data, 16);
            decoder->has_checksum_key = 1;

        } else if ( arity == 2 && enif_is_identical(tuple[0], enif_make_atom(env, "checksum_policy")) ) {
            /* Perl's names and aliases. Perl spells some with hyphens and
             * some with underscores; here either works in every name. */
            char p[32];
            int i;
            if (enif_get_atom(env, tuple[1], p, sizeof(p), ERL_NIF_LATIN1) <= 0)
                p[0] = 0;
            for (i = 0; p[i]; i++)
                if (p[i] == '-') p[i] = '_';
#define POLICY_IS(name) (strcmp(p, name) == 0)
            decoder->checksum_min_mode = 1;
            if      (POLICY_IS("verify_if_available"))
                decoder->checksum_policy = CHECKSUM_VERIFY_IF_AVAILABLE;
            else if (POLICY_IS("die") || POLICY_IS("allow_unsigned"))
                decoder->checksum_policy = CHECKSUM_DIE;
            else if (POLICY_IS("require_key") || POLICY_IS("require") || POLICY_IS("require_v1"))
                decoder->checksum_policy = CHECKSUM_REQUIRE_KEY;
            else if (POLICY_IS("require_v2")) {
                decoder->checksum_policy = CHECKSUM_REQUIRE_KEY;
                decoder->checksum_min_mode = 2;
            } else if (POLICY_IS("require_v3")) {
                decoder->checksum_policy = CHECKSUM_REQUIRE_KEY;
                decoder->checksum_min_mode = 3;
            } else if (POLICY_IS("ignore") || POLICY_IS("ignore_warn"))
                decoder->checksum_policy = CHECKSUM_IGNORE;
#undef POLICY_IS
            else {
                return parse_error( st, env, "Unknown checksum_policy", option );
            }

        } else {
            return parse_error( st, env, "Not supported option: ", tuple[0] );
        }
    }


    if (decoder->checksum_policy == CHECKSUM_REQUIRE_KEY && !decoder->has_checksum_key) {
        return make_error(st, env, "checksum_policy require_key, require_v2 or require_v3 needs a checksum_key");
    }

    return decoder_iterate( env
                          , sizeof(arguments) / sizeof(arguments[0]) 
                          , arguments);
}

ERL_NIF_TERM
decoder_iterate(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    SerealConstants* st = (SerealConstants*) enif_priv_data(env);
    
    Decoder* decoder;
    ErlNifBinary input;

    /* curr is the map being filled when a hash is open at a yield */
    if(   argc != 5
      || !enif_inspect_binary(env, argv[0], &input)
      || !enif_get_resource(env, argv[1], st->resource_decoder, (void**) &decoder)
      || !enif_is_list(env, argv[2])
      || !(enif_is_list(env, argv[3]) || enif_is_map(env, argv[3]))
      || !enif_is_map(env, argv[4])) {

        return enif_make_badarg(env);
    }

    dec_init(decoder, env, argv[0], &input);
    ERL_NIF_TERM objs = argv[2];
    ERL_NIF_TERM curr = argv[3];
    /* Tracked values by body offset, for REFP. The map travels through
     * Erlang between calls like objs and curr, so the values stay on the
     * decoding process heap and a REFP reuses the very term: copying them
     * into a private env would flatten shared structure, and a small
     * document of nested REFPs would then expand exponentially. */
    ERL_NIF_TERM refs = argv[4];

    size_t start = decoder->pos;
    debug_print("Starting parsing from pos: %zu\n", start);

    ErlNifUInt64 header_size;

    /* First time: check header */
    if(! decoder->header_parsed ) {

        debug_print("Parsing header from %zu\n", start);

        decoder->header_parsed = 1;

        const char* errorMsg = NULL;

        int magic_string = 1,
            high_magic_string = 1;

        int version_encoding;
        int version;
        int encoding_flags;

        int is_zlib_encoded = 0;
        int is_zstd_encoded = 0;
        int is_snappy_encoded = 0;
        int is_snappyincr_encoded = 0;

        // SRL_MAGIC_STRLEN + PROTOCOL_LENGTH + OPTIONAL-HEADER-SIZE(at least 1 byte) + DATA(at least 1 byte)
        if (decoder->len < SRL_MAGIC_STRLEN + 1 + 1 + 1){
            errorMsg = "Sereal lacks data";

            // yeah, this is correct. check usage
        } else if (  (high_magic_string = strncmp((const char*) decoder->buffer, SRL_MAGIC_STRING, SRL_MAGIC_STRLEN))
                  && (magic_string = strncmp((const char*) decoder->buffer, SRL_MAGIC_STRING_HIGHBIT, SRL_MAGIC_STRLEN))) {

            errorMsg = "Wrong magic string for Sereal";

        }

        /* too short to hold a version byte: version 0, reported below */
        version_encoding = decoder->len > SRL_MAGIC_STRLEN ? decoder->buffer[SRL_MAGIC_STRLEN] : 0;
        version = version_encoding & SRL_PROTOCOL_VERSION_MASK;
        encoding_flags = version_encoding & SRL_PROTOCOL_ENCODING_MASK;

        if (      version <= 0
             || version > 7
             || ( version < 3 && high_magic_string )
             || ( version > 2 && magic_string ) ) {
            errorMsg = "Unsupported Sereal versions/protocol";
        }
        decoder->version = version;

        int is_checksummed = 0;
        if ( (encoding_flags & SRL_PROTOCOL_ENCODING_CHECKSUM) && version >= 6 ) {
            /* types 8-12: the keyed-checksum forms of types 0-4, whose
             * envelope follows the header suffix */
            is_checksummed = 1;
            encoding_flags &= ~SRL_PROTOCOL_ENCODING_CHECKSUM;
        }

        if ( encoding_flags & SRL_PROTOCOL_ENCODING_CHECKSUM ) {
            if (errorMsg == NULL)
                errorMsg = "Sereal document type is not valid for its protocol version";
            encoding_flags = -1;
        } else if (  ( encoding_flags == SRL_PROTOCOL_ENCODING_SNAPPY && version != 1 && !is_checksummed )
                  || ( encoding_flags == SRL_PROTOCOL_ENCODING_ZLIB && version < 3 ) ) {
            /* type 1 exists only in v1, zlib only from v3 */
            if (errorMsg == NULL)
                errorMsg = "Sereal document type is not valid for its protocol version";
            encoding_flags = -1;
        }

        switch(encoding_flags) {

            case -1:
                break;

            case SRL_PROTOCOL_ENCODING_RAW:
                /* no op */
                debug_print("Encoding is Raw\n");            
                break;

            case SRL_PROTOCOL_ENCODING_SNAPPY:
                debug_print("Encoding is Snappy\n");            
                is_snappy_encoded = 1;
                break;

            case SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL:
                debug_print("Encoding is Snappy Incr\n");            
                is_snappy_encoded = is_snappyincr_encoded = 1;            
                break;

            case SRL_PROTOCOL_ENCODING_ZSTD:
                if (version < 4) {
                    errorMsg = "Sereal document type is not valid for its protocol version";
                }
                is_zstd_encoded = 1;
                break;

            case SRL_PROTOCOL_ENCODING_ZLIB:
                debug_print("Encoding is Zlib\n");            
                is_zlib_encoded = 1;
                break;
            
            default:
                errorMsg = "Sereal document encoded in an unknown format";
        }

        if(errorMsg != NULL){
            return dec_error(decoder, errorMsg);
        }

        debug_print("Header version is %d\n", version);

        // move after magic string and protocol version
        decoder->pos += SRL_MAGIC_STRLEN + 1;
    
        if (!read_varint(decoder, &header_size) || header_size > (ErlNifUInt64) (decoder->len - decoder->pos)) {
            return dec_error(decoder, "Sereal header suffix overruns the document");
        }

        debug_print("header size: %lu, d->pos = %d\n", header_size, decoder->pos);
    
        //TODO: add code for processing the header
        decoder->pos += header_size;

        if (is_checksummed) {
            const char *msg = read_checksum_envelope(decoder);
            if (msg != NULL)
                return dec_error(decoder, msg);
        } else if (decoder->checksum_policy == CHECKSUM_REQUIRE_KEY) {
            return dec_error(decoder, "checksum_policy requires a protected document");
        }

        /* v1 offsets are absolute: in a compressed v1 document they count as
         * if the decompressed body followed the header directly */
        int compressed_body_pos = version < 2 ? -decoder->pos : -1;

        ErlNifSInt64 compressed_len;
        uint32_t uncompressed_len;
        int decompress_ok;
        int header_len;
        ErlNifBinary uncompressed;

        if (version < 2) {
            decoder->body_pos = 0;
        } else {
            decoder->body_pos = decoder->pos - 1;
        }

        if (is_snappy_encoded) {
            if (is_snappyincr_encoded) {
                ErlNifUInt64 framed;
                if (!read_varint(decoder, &framed) || framed > (ErlNifUInt64) (decoder->len - decoder->pos)) {
                    return dec_error(decoder, "Snappy length overruns the document");
                }
                compressed_len = framed;
            } else {
                compressed_len = decoder->len - decoder->pos;
            }            
            debug_print("snappy compressed len %lu\n", compressed_len);

            // decoder->pos is now at start of compressed payload
            debug_print("unsnappying\n");

            unsigned char *old_pos;
            old_pos = (unsigned char * ) (decoder->buffer + decoder->pos * sizeof(unsigned char) );
            header_len = csnappy_get_uncompressed_length(
                (char *)old_pos,
                compressed_len,
                &uncompressed_len
            );
            /* Snappy expands at most about 21 times; refuse larger claims
             * before allocating */
            if (  header_len == CSNAPPY_E_HEADER_BAD
               || (ErlNifUInt64) uncompressed_len > (ErlNifUInt64) compressed_len * 32 + 64
               || uncompressed_len > INT_MAX ) {
                return dec_error(decoder, "Invalid Snappy header in Snappy-compressed Sereal packet");
            }

            /* allocate a new buffer for uncompressed data*/
            if (!enif_alloc_binary((size_t) uncompressed_len, &uncompressed)) {
                return dec_error(decoder, "Allocation of the Snappy output failed");
            }

            decompress_ok = csnappy_decompress_noheader((char *) (old_pos + header_len),
                compressed_len - header_len,
                (char *) uncompressed.data,
                &uncompressed_len);
            if ( decompress_ok != 0 ) {
                enif_release_binary(&uncompressed);
                return dec_error(decoder, "Snappy decompression of Sereal packet payload failed");
            }
             debug_print(" decompress OK: %s\n", uncompressed.data);

             // we fix decoder pos and len, then immediately return, to allow
             // Erlang to iterate again. No need to set input and buffer,
             // because they'll be irrelevant as soon as we return to Erlang,
             // and will be set again at the start of the next iteration

             decoder->pos = 0;
             decoder->len = uncompressed_len;
             decoder->body_pos = compressed_body_pos;

             ERL_NIF_TERM new_input = enif_make_binary(env, &uncompressed);

             return enif_make_tuple6 (
                    env,
                    st->atom_partial,
                    argv[1],
                    objs,
                    curr,
                    refs,
                    new_input
             );

        } else if (is_zstd_encoded) {

             /* <compressed length varint> <zstd frame declaring its content size> */
             ErlNifUInt64 compressed_len;
             if (  !read_varint(decoder, &compressed_len)
                || compressed_len > (ErlNifUInt64) (decoder->len - decoder->pos) ) {
                 return dec_error(decoder, "Zstd length overruns the document");
             }
             const unsigned char *frame = decoder->buffer + decoder->pos;
             unsigned long long content = ZSTD_getFrameContentSize(frame, (size_t) compressed_len);
             if (content == 0 || content >= ZSTD_CONTENTSIZE_ERROR) {
                 return dec_error(decoder, "Invalid zstd frame or unknown uncompressed size");
             }
             /* a block of at most 128 KiB costs at least 4 bytes, so a frame
              * expands at most 32768 times: refuse larger claims up front */
             if (content > compressed_len * 32768 + 65536 || content > INT_MAX) {
                 return dec_error(decoder, "Zstd uncompressed size is implausibly large");
             }

             ErlNifBinary uncompressed;
             if (!enif_alloc_binary((size_t) content, &uncompressed)) {
                 return dec_error(decoder, "Allocation of the zstd output failed");
             }
             size_t got = ZSTD_decompress(uncompressed.data, (size_t) content, frame, (size_t) compressed_len);
             if (ZSTD_isError(got) || got != content) {
                 enif_release_binary(&uncompressed);
                 return dec_error(decoder, "Zstd decompression of Sereal packet payload failed");
             }

             decoder->pos = 0;
             decoder->len = (int) content;
             decoder->body_pos = compressed_body_pos;

             ERL_NIF_TERM new_input = enif_make_binary(env, &uncompressed);
             return enif_make_tuple6(env, st->atom_partial, argv[1], objs, curr, refs, new_input);

        } else if (is_zlib_encoded) {

             ErlNifUInt64 uncompressed_len, compressed_len;
             /* zlib expands at most 1032 times: refuse larger claims before
              * allocating, and require the compressed bytes to be present */
             if (  !read_varint(decoder, &uncompressed_len) || !read_varint(decoder, &compressed_len)
                || compressed_len > (ErlNifUInt64) (decoder->len - decoder->pos)
                || uncompressed_len > compressed_len * 1032 + 64
                || uncompressed_len > INT_MAX ) {
                 return dec_error(decoder, "Invalid zlib lengths in Sereal header");
             }

             // decoder->pos is now at start of compressed payload
             debug_print("unzipping\n");
             debug_print(" compressed_len : %ld\n", compressed_len);
             debug_print(" uncompressed_len : %ld\n", uncompressed_len);

             
             mz_ulong tmp = uncompressed_len;
             ErlNifBinary uncompressed;

             /* allocate a new buffer for uncompressed data*/
             if (!enif_alloc_binary((size_t) uncompressed_len, &uncompressed)) {
                 return dec_error(decoder, "Allocation of the zlib output failed");
             }

             unsigned char *compressed = (unsigned char * ) (decoder->buffer + decoder->pos * sizeof(unsigned char) );

             int decompress_ok = mz_uncompress(
                                           (unsigned char *) uncompressed.data,
                                           &tmp,
                                           (const unsigned char *) compressed,
                                           compressed_len
                                           );

             debug_print(" decompress OK: %i\n", decompress_ok);
             if (decompress_ok != Z_OK || tmp != uncompressed_len) {
                 enif_release_binary(&uncompressed);
                 return dec_error(decoder, "ZLIB decompression of Sereal packet payload failed");
             }

             // we fix decoder pos and len, then immediately return, to allow
             // Erlang to iterate again. No need to set input and buffer,
             // because they'll be irrelevant as soon as we return to Erlang,
             // and will be set again at the start of the next iteration

             decoder->pos = 0;
             decoder->len = tmp;
             decoder->body_pos = compressed_body_pos;

             ERL_NIF_TERM new_input = enif_make_binary(env, &uncompressed);

             return enif_make_tuple6(
                    env,
                    st->atom_partial,
                    argv[1],
                    objs,
                    curr,
                    refs,
                    new_input
                );
         }


    }

    int len;
    float float_value;
    double double_value;

    ErlNifSInt64 int64_value;
    ERL_NIF_TERM key;
    ERL_NIF_TERM val = decoder->atoms->atom_undefined;
    ERL_NIF_TERM result;

    if ( decoder->version >= 7 && !decoder->decl_done ) {
        const char *msg = read_declarations(decoder);
        if (msg != NULL)
            return dec_error(decoder, msg);
    } else if ( !decoder->decl_done ) {
        /* Before v7 the first value starts the body. COPY, ALIAS and
         * OBJECTV offsets may not point before it: in a compressed v1
         * document an offset into the header would land before the
         * decompressed buffer. */
        decoder->decl_done = 1;
        decoder->value_start = decoder->pos - decoder->body_pos;
    }

    while(1) {

        debug_print("==LOOP== iter. state: %d, pos = %d\n", dec_current(decoder), decoder->pos);

        /* check for processed data to bypass starvation */
        if(should_yield(decoder->pos - start, decoder->bytes_per_iter)) {

            debug_print("==YIELDING== state: %d, pos = %d\n", dec_current(decoder), decoder->pos);
            
            consume_timeslice(env, decoder->pos - start, decoder->bytes_per_iter);
            
            return enif_make_tuple5(
                    env,
                    st->atom_partial,
                    argv[1],
                    objs,
                    curr,
                    refs
                );
        }

        if ( decoder->status_stack_failed ) {
            result = dec_error(decoder, "out of memory");
            goto done;
        }

        if ( dec_current(decoder) == ST_DONE ) {
            
            debug_print("current state: ST_DONE\n");

            if(decoder->pos == decoder->len){
                result = make_ok(st, env, curr);

            } else {
                result = dec_error(decoder, "Wrong structured Sereal");
            }

            goto done;
        }

        if ( dec_current(decoder) == ST_TRACK ) {
            
            ERL_NIF_TERM item_to_track;

            ERL_NIF_TERM ignore_me;

            status_stack_pop(decoder, ST_TRACK);

            debug_print("current state: ST_TRACK\n");
            if (! enif_get_list_cell(env, curr, &item_to_track, &ignore_me)) {
                result = dec_error(decoder, "internal_error");
                goto done;
            }
            debug_print("got item\n");
            int pos = ref_stack_pop(decoder);
            debug_print("adding item for pos %d\n", pos);
            /* a later track of the same offset replaces the earlier one */
            if (!enif_make_map_put(env, refs, enif_make_int(env, pos), item_to_track, &refs)) {
                result = dec_error(decoder, "internal_error");
                goto done;
            }
            debug_print("added item from pos %d\n", pos);
            continue;
        }

        if ( dec_current(decoder) == ST_JUMP ) {
            status_stack_pop(decoder, ST_JUMP);
            int jump;
            jump = ref_stack_pop(decoder);
            debug_print("JUMPING TO %d + %d\n", jump, decoder->body_pos);
            decoder->pos = jump + decoder->body_pos;
            continue;
        }

        if ( dec_current(decoder) == ST_JUMP_FROM_ZERO ) {
            status_stack_pop(decoder, ST_JUMP_FROM_ZERO);
            decoder->jump_depth--;
            int jump;
            jump = ref_stack_pop(decoder);
            debug_print("JUMPING TO %d\n", jump);
            decoder->pos = jump;
            continue;
        }

        if ( dec_current(decoder) == ST_ARRAY_CLOSE ) {

            status_stack_pop(decoder, ST_ARRAY_CLOSE);

            /* if option is on we convert ARRAYREFs to Erlang lists, not arrays */
            if (decoder->options & DECODE_ARRAYREF_TO_LIST) {
                val = make_array(env, curr);

                if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                    result = dec_error(decoder, "Internal_error 2");
                    goto done;
                }

                curr = enif_make_list_cell(env, val, curr);
                continue;

            } else {
                // arrays are converted in Erlang to moduled arrays
                return enif_make_tuple5 (
                        env,
                        st->atom_convert,
                        argv[1],
                        objs,
                        curr,
                        refs
                 );
            }

        }

        if ( dec_current(decoder) == ST_HASH_PAIR ) {

            status_stack_pop(decoder, ST_HASH_PAIR);

            enif_get_list_cell(env, curr, &val, &curr);
            enif_get_list_cell(env, curr, &key, &curr);
 
#if SEREAL_MAP_SUPPORT
            ERL_NIF_TERM new_map;
            if ( !enif_make_map_put(env, curr, key, val, &new_map) ){
                return make_error(st, env, "Map decoding failed: ill-formed key-value pair");
            } 
            curr = new_map;
#else 
            val  = enif_make_tuple2(env, key, val);
            curr = enif_make_list_cell(env, val, curr);
#endif

            continue;
        }

        if (  dec_current(decoder) == ST_WRAP_OBJECT
           || dec_current(decoder) == ST_WRAP_FROZEN
           || dec_current(decoder) == ST_WRAP_REGEXP ) {

            /* {perl_object, Class, Data}, {perl_frozen_object, Class, Data}
             * (Data is the FREEZE result array) or {perl_regexp, Pattern,
             * Modifiers}, as the other ports' PerlObject and PerlRegexp */
            int state = dec_current(decoder);
            status_stack_pop(decoder, state);

            ERL_NIF_TERM first, second;
            enif_get_list_cell(env, curr, &second, &curr);
            enif_get_list_cell(env, curr, &first, &curr);

            if (  !enif_is_binary(env, first)
               || (state == ST_WRAP_REGEXP && !enif_is_binary(env, second)) ) {
                result = dec_error(decoder, state == ST_WRAP_REGEXP
                                   ? "REGEXP pattern and modifiers must be strings"
                                   : "Object class name must be a string");
                goto done;
            }

            /* Perl writes qr// as an object of class Regexp around the REGEXP */
            int arity;
            const ERL_NIF_TERM *inner;
            ErlNifBinary cls;
            if (  state == ST_WRAP_OBJECT && enif_inspect_binary(env, first, &cls)
               && cls.size == 6 && memcmp(cls.data, "Regexp", 6) == 0
               && enif_get_tuple(env, second, &arity, &inner) && arity == 3
               && enif_is_identical(inner[0], enif_make_atom(env, "perl_regexp")) ) {
                curr = enif_make_list_cell(env, second, curr);
                continue;
            }

            val = enif_make_tuple3(env,
                    enif_make_atom(env, state == ST_WRAP_OBJECT ? "perl_object"
                                      : state == ST_WRAP_FROZEN ? "perl_frozen_object"
                                      : "perl_regexp"),
                    first, second);
            curr = enif_make_list_cell(env, val, curr);
            continue;
        }

        if ( dec_current(decoder) == ST_HASH_CLOSE ) {

            status_stack_pop(decoder, ST_HASH_CLOSE);

#if SEREAL_MAP_SUPPORT
            val = curr;
#else
            /* val = make_hash(env, curr, list_len); */
            val = enif_make_tuple1(env, curr);
#endif

            if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                result = dec_error(decoder, "internal_error 3");
                goto done;
            }

            curr = enif_make_list_cell(env, val, curr);
            continue;
        }

        if (decoder->pos >= decoder->len) {
            result = dec_error(decoder, "internal_error 4");
            goto done;
            break;
        }

        unsigned char tag = decoder->buffer[decoder->pos];

        if (tag & SRL_HDR_TRACK_FLAG) {
            tag = tag & ~SRL_HDR_TRACK_FLAG;
            debug_print("tag must be tracked\n");

            ref_stack_push(decoder, decoder->pos - decoder->body_pos);

            status_stack_pop(decoder, ST_VALUE);
            status_stack_push(decoder, ST_TRACK);
            status_stack_push(decoder, ST_VALUE);
            debug_print("pushed ST_TRACK\n");
        }

        switch(dec_current(decoder)) {
            case ST_VALUE:
                debug_print("current state ST_VALUE\n");

                if ( tag <= SRL_HDR_POS_HIGH ) {
                    debug_print("POSITIVE INTEGER tag %d, d->pos = %d\n", (int)tag, decoder->pos);

                    decoder->pos++;
                    status_stack_pop(decoder, ST_VALUE);

                    val = enif_make_int(decoder->env, (int)tag);
                    curr = enif_make_list_cell(env, val, curr);

                } else if ( tag <= SRL_HDR_NEG_HIGH) {
                    debug_print("NEGATIVE INTEGER tag %d, d->pos = %d\n", (int)tag, decoder->pos);

                    decoder->pos++;
                    status_stack_pop(decoder, ST_VALUE);
                    
                    /* Small NEGs are from 16 to 31 in reverse order: (-16, -15.. , -1) */
                    val  = enif_make_int(decoder->env, (int)tag - 32);
                    curr = enif_make_list_cell(env, val, curr);
                
                } else if ( IS_SRL_HDR_SHORT_BINARY(tag) ) {

                    len = SRL_HDR_SHORT_BINARY_LEN_FROM_TAG(tag);
                    decoder->pos++;

                    debug_print("SHORT_BINARY of len %d, d->pos = %d\n", len, decoder->pos);
                    status_stack_pop(decoder, ST_VALUE);

                    REQUIRE_BYTES(len, "SHORT_BINARY");
                    val  = enif_make_sub_binary(decoder->env, decoder->input, decoder->pos, len);
                    curr = enif_make_list_cell(env, val, curr);
                    
                    debug_print("SHORT_BINARY value = %*c\n", len, tag);
                    decoder->pos += len;

                } else if ( IS_SRL_HDR_HASHREF(tag) ) {

                    len = tag & 0xF;
                    decoder->pos++;

                    debug_print("SHORT HASHREF of len %d, d->pos = %d\n", len, decoder->pos);
                    status_stack_pop(decoder, ST_VALUE);

                    objs = enif_make_list_cell(env, curr, objs);

#if SEREAL_MAP_SUPPORT
                    curr = enif_make_new_map(env);
#else 
                    // create the temp list to store array elements in it
                    curr = enif_make_list(env, 0);
#endif
                    status_stack_push(decoder, ST_HASH_CLOSE);
                    while (len-- > 0) {
                        status_stack_push(decoder, ST_HASH_PAIR);
                        status_stack_push(decoder, ST_VALUE);
                        status_stack_push(decoder, ST_VALUE);
                    }

                } else if ( IS_SRL_HDR_ARRAYREF(tag) ) {

                    len = tag & 0xF;
                    decoder->pos++;
                    
                    debug_print("SHORT ARRAY of len %d, d->pos = %d\n", len, decoder->pos);
                    status_stack_pop(decoder, ST_VALUE);

                    // create the temp list to store array elements in it
                    objs = enif_make_list_cell(env, curr, objs);
                    curr = enif_make_list(env, 0);

                    status_stack_push(decoder, ST_ARRAY_CLOSE);
                    while (len-- > 0) {
                        status_stack_push(decoder, ST_VALUE);
                    }

                } else {

                 switch(tag) {

                    case SRL_HDR_VARINT:
                        debug_print("VARINT, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        READ_VARINT_OR_FAIL(int64_value);

                        /* VARINT is unsigned: values above INT64_MAX stay positive */
                        val  = enif_make_uint64(decoder->env, (ErlNifUInt64) int64_value);
                        curr = enif_make_list_cell(decoder->env, val, curr);

                        debug_print("VARINT value = %ld\n", int64_value);
                        break;

                    case SRL_HDR_ZIGZAG:
                        debug_print("ZIGZAG, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        ErlNifUInt64 _value;
                        READ_VARINT_OR_FAIL(_value);
                        
                        /* even values are non-negative; odd n is -(n >> 1) - 1, which
                         * reaches INT64_MIN without overflow */
                        if ( _value & 1 ) {
                            val = enif_make_int64(decoder->env, -(ErlNifSInt64) (_value >> 1) - 1);
                        } else {
                            val = enif_make_uint64(decoder->env, _value >> 1);
                        }
                        curr = enif_make_list_cell(decoder->env, val, curr);

                        break;

                    case SRL_HDR_FLOAT:
                        debug_print("FLOAT, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        if (decoder->pos + 4 > decoder->len) {
                            result = dec_error(decoder, "Truncated FLOAT");
                            goto done;
                        }
                        read_ordered(decoder, &float_value, sizeof(float));
                        debug_print("FLOAT value = %f\n", float_value);

                        val = make_float(decoder, (double) float_value);
                        curr = enif_make_list_cell(decoder->env, val, curr);

                        break;

                    case SRL_HDR_DOUBLE:
                        debug_print("DOUBLE, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        if (decoder->pos + 8 > decoder->len) {
                            result = dec_error(decoder, "Truncated DOUBLE");
                            goto done;
                        }
                        read_ordered(decoder, &double_value, sizeof(double));
                        debug_print("DOUBLE value = %f\n", double_value);

                        val = make_float(decoder, double_value);
                        curr = enif_make_list_cell(decoder->env, val, curr);

                        break;

                    case SRL_HDR_LONG_DOUBLE:
                        //TODO: add support
                        debug_print("LONG DOUBLE (not supported), d->pos = %d\n", decoder->pos);
                        result = dec_error(decoder, "long double not supported");

                        goto done;
                        break;

                    case SRL_HDR_UNDEF:
                        debug_print("UNDEF, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        curr = enif_make_list_cell(decoder->env, decoder->atoms->atom_undefined, curr);

                        break;

                    case SRL_HDR_BINARY:

                        debug_print("BINARY, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        
                        READ_VARINT_OR_FAIL(int64_value);
                        
                        if (int64_value < 0) {
                            result = dec_error(decoder, "String length out of range");
                            goto done;
                        }
                        REQUIRE_BYTES(int64_value, "String");
                        val  = enif_make_sub_binary(decoder->env, decoder->input, decoder->pos, int64_value);
                        curr = enif_make_list_cell(env, val, curr);
                        
                        decoder->pos += int64_value;
                        
                        break;

                    case SRL_HDR_STR_UTF8:
                        debug_print("STR_UTF8, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        
                        READ_VARINT_OR_FAIL(int64_value);

                        if (int64_value < 0) {
                            result = dec_error(decoder, "String length out of range");
                            goto done;
                        }
                        REQUIRE_BYTES(int64_value, "String");
                        val  = enif_make_sub_binary(decoder->env, decoder->input, decoder->pos, int64_value);
                        curr = enif_make_list_cell(env, val, curr);
                        
                        decoder->pos += int64_value;

                        break;

                    case SRL_HDR_REFN:
                        debug_print("REFN - ignored, d->pos = %d\n", decoder->pos);
                        decoder->pos++;
                        break;

                    case SRL_HDR_REFP:
                        debug_print("REFP, d->pos = %d\n", decoder->pos);
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        READ_VARINT_OR_FAIL(int64_value);
                        if (int64_value < 0 || int64_value > INT_MAX) {
                            result = dec_error(decoder, "REFP offset out of range");
                            goto done;
                        }
                        debug_print("REFP, MUST LOOK FOR %d\n", (int)int64_value);
                        
                        if (int64_value < decoder->value_start) {
                            result = dec_error(decoder, "REFP offset points before the first value");
                            goto done;
                        }
                        /* A value still being decoded is not in the map yet,
                         * so a REFP back into its own container (a cycle,
                         * which Erlang terms cannot express) fails here too */
                        if (!enif_get_map_value(env, refs, enif_make_int(env, (int)int64_value), &val)) {
                            if (ref_target_pending(decoder, (int)int64_value))
                                result = dec_error(decoder, "cyclic references cannot be decoded in Erlang");
                            else
                                result = dec_error(decoder, "failed to find ref");
                            goto done;
                        }
                        debug_print("found the reference!\n");
                        curr = enif_make_list_cell(env, val, curr);

                        break;

                    case SRL_HDR_HASH: {
                        debug_print("HASH d->pos = %d\n", decoder->pos);

                        decoder->pos++;
                        status_stack_pop(decoder, ST_VALUE);

                        // create the temp list to store hash elements in it
                        objs = enif_make_list_cell(env, curr, objs);
                        
#if SEREAL_MAP_SUPPORT
                        curr = enif_make_new_map(env);
#else 
                        curr = enif_make_list(env, 0);
#endif

                        status_stack_push(decoder, ST_HASH_CLOSE);
                        
                        // read the hash length
                        READ_VARINT_OR_FAIL(int64_value);
                        debug_print("HASH: %ld pairs\n", int64_value);
                        /* every pair takes at least two bytes: a larger count is
                         * a lie that would only grow the state stack */
                        if (int64_value < 0 || int64_value > (decoder->len - decoder->pos) / 2) {
                            result = dec_error(decoder, "HASH count exceeds the document");
                            goto done;
                        }
                        if (!status_stack_reserve(decoder, 3 * int64_value)) {
                            result = dec_error(decoder, "out of memory");
                            goto done;
                        }

                        while (int64_value-- > 0) {
                            status_stack_push(decoder, ST_HASH_PAIR);
                            status_stack_push(decoder, ST_VALUE);
                            status_stack_push(decoder, ST_VALUE);
                        }
                    }
                    break;

                    case SRL_HDR_ARRAY:
                        debug_print("ARRAY, d->pos = %d\n", decoder->pos);

                        decoder->pos++;
                        status_stack_pop(decoder, ST_VALUE);

                        // create the temp list to store array elements in it
                        objs = enif_make_list_cell(env, curr, objs);
                        curr = enif_make_list(env, 0);

                        status_stack_push(decoder, ST_ARRAY_CLOSE);

                        // read the array length
                        READ_VARINT_OR_FAIL(int64_value);
                        /* every element takes at least one byte */
                        if (int64_value < 0 || int64_value > decoder->len - decoder->pos) {
                            result = dec_error(decoder, "ARRAY count exceeds the document");
                            goto done;
                        }
                        if (!status_stack_reserve(decoder, int64_value)) {
                            result = dec_error(decoder, "out of memory");
                            goto done;
                        }
                        while (int64_value-- > 0) {
                            status_stack_push(decoder, ST_VALUE);
                        }
                        break;

                    case SRL_HDR_OBJECT:
                    case SRL_HDR_OBJECT_FREEZE:
                        /* <OBJECT> <class STR> <ITEM>: read the class, then the data */
                        debug_print("OBJECT, d->pos = %d\n", decoder->pos);
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        status_stack_push(decoder, tag == SRL_HDR_OBJECT ? ST_WRAP_OBJECT : ST_WRAP_FROZEN);
                        status_stack_push(decoder, ST_VALUE);
                        status_stack_push(decoder, ST_VALUE);
                        break;

                    case SRL_HDR_OBJECTV:
                    case SRL_HDR_OBJECTV_FREEZE: {
                        /* <OBJECTV> <offset of an earlier class STR> <ITEM>: jump
                         * to the class name as COPY does, come back, read the data */
                        debug_print("OBJECTV, d->pos = %d\n", decoder->pos);
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        ErlNifUInt64 offset;
                        if (  !read_varint(decoder, &offset) || offset < (ErlNifUInt64) decoder->value_start
                           || offset + decoder->body_pos >= (ErlNifUInt64) decoder->pos ) {
                            result = dec_error(decoder, "OBJECTV class offset out of range");
                            goto done;
                        }
                        if (decoder->jump_depth > 0) {
                            result = dec_error(decoder, "OBJECTV inside a COPY is not allowed");
                            goto done;
                        }
                        decoder->jump_depth++;
                        status_stack_push(decoder, tag == SRL_HDR_OBJECTV ? ST_WRAP_OBJECT : ST_WRAP_FROZEN);
                        status_stack_push(decoder, ST_VALUE);
                        ref_stack_push(decoder, decoder->pos);
                        status_stack_push(decoder, ST_JUMP_FROM_ZERO);
                        status_stack_push(decoder, ST_VALUE);
                        decoder->pos = (int) offset + decoder->body_pos;
                        break;
                    }

                    case SRL_HDR_ALIAS:
                        /* ALIAS names a tracked value, like REFP. Erlang has
                         * no aliases, so it yields the same term, shared from
                         * the tracked-term map rather than decoded again. */
                        debug_print("ALIAS, d->pos = %d\n", decoder->pos);
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        READ_VARINT_OR_FAIL(int64_value);
                        if (int64_value < decoder->value_start || int64_value > INT_MAX) {
                            result = dec_error(decoder, "ALIAS offset out of range");
                            goto done;
                        }
                        if (!enif_get_map_value(env, refs, enif_make_int(env, (int)int64_value), &val)) {
                            if (ref_target_pending(decoder, (int)int64_value))
                                result = dec_error(decoder, "cyclic references cannot be decoded in Erlang");
                            else
                                result = dec_error(decoder, "ALIAS target is not a tracked value");
                            goto done;
                        }
                        curr = enif_make_list_cell(env, val, curr);
                        break;

                    case SRL_HDR_COPY: {
                        debug_print("COPY, d->pos = %d\n", decoder->pos);
                        int copy_tag_pos = decoder->pos;
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        READ_VARINT_OR_FAIL(int64_value);
                        debug_print("COPY, MUST JUMP TO %d + %d\n", decoder->body_pos, (int)int64_value);

                        /* the target must come before this tag, and may not itself
                         * jump: otherwise a COPY can expand itself forever */
                        if (  int64_value < decoder->value_start
                           || (int)int64_value + decoder->body_pos >= copy_tag_pos ) {
                            result = dec_error(decoder, "COPY offset out of range");
                            goto done;
                        }
                        /* COPY may only repeat a string: a COPY of anything
                         * else was never legal, and repeating a container a
                         * few bytes at a time multiplies the decoded data */
                        {
                            unsigned char target = decoder->buffer[(int)int64_value + decoder->body_pos]
                                                 & ~SRL_HDR_TRACK_FLAG;
                            if (  target != SRL_HDR_BINARY && target != SRL_HDR_STR_UTF8
                               && (target < SRL_HDR_SHORT_BINARY_LOW || target > SRL_HDR_SHORT_BINARY_HIGH) ) {
                                result = dec_error(decoder, "COPY target is not a string");
                                goto done;
                            }
                        }
                        if (decoder->jump_depth > 0) {
                            result = dec_error(decoder, "COPY inside a COPY is not allowed");
                            goto done;
                        }
                        decoder->jump_depth++;
                        debug_print("THEN WE'LL JUMP TO HERE: %d\n", decoder->pos);
                        ref_stack_push(decoder, decoder->pos);

                        // jump to the refered position
                        decoder->pos = (int)int64_value + decoder->body_pos;

                        // push the fact that we need to read a value, then come back here.
                        status_stack_push(decoder, ST_JUMP_FROM_ZERO);
                        status_stack_push(decoder, ST_VALUE);

                        break;
                    }

                    case SRL_HDR_WEAKEN:
                        debug_print("WEAKEN - ignored, d->pos = %d\n", decoder->pos);
                        decoder->pos++;
                        break;

                    case SRL_HDR_REGEXP:
                        /* <REGEXP> <pattern STR> <modifiers STR> */
                        debug_print("REGEXP, d->pos = %d\n", decoder->pos);
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        status_stack_push(decoder, ST_WRAP_REGEXP);
                        status_stack_push(decoder, ST_VALUE);
                        status_stack_push(decoder, ST_VALUE);
                        break;

                    case SRL_HDR_CANONICAL_UNDEF:
                        debug_print("CANONICAL UNDEF, d->pos = %d\n", decoder->pos);
                        REQUIRE_VERSION(3, "CANONICAL_UNDEF");

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        curr = enif_make_list_cell(decoder->env, decoder->atoms->atom_undefined, curr);
                        break;

                    case SRL_HDR_FALSE:
                        debug_print("FALSE, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        curr = enif_make_list_cell(decoder->env, decoder->atoms->atom_false, curr);
                        break;

                    case SRL_HDR_TRUE:
                        debug_print("TRUE, d->pos = %d\n", decoder->pos);

                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;

                        curr = enif_make_list_cell(decoder->env, decoder->atoms->atom_true, curr);
                        break;

                    case SRL_HDR_NO:
                    case SRL_HDR_YES:
                        REQUIRE_VERSION(5, "YES and NO");
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        curr = enif_make_list_cell(decoder->env,
                                    tag == SRL_HDR_YES ? decoder->atoms->atom_true : decoder->atoms->atom_false, curr);
                        break;

                    case SRL_HDR_FLOAT_128: {
                        REQUIRE_VERSION(5, "FLOAT_128");
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        if (decoder->pos + 16 > decoder->len) {
                            result = dec_error(decoder, "Truncated FLOAT_128");
                            goto done;
                        }
                        /* binary128 in host order before v7, little endian from v7 */
                        unsigned char b[16];
                        read_ordered(decoder, b, 16);
                        uint64_t lo = 0, hi = 0;
                        int i;
                        for (i = 7; i >= 0; i--) {
                            lo = (lo << 8) | b[host_is_le() ? i : 15 - i];
                            hi = (hi << 8) | b[host_is_le() ? 8 + i : 7 - i];
                        }
                        /* Erlang has no binary128: round to the nearest double */
                        val = make_float(decoder, srl_binary128_to_double(hi, lo));
                        curr = enif_make_list_cell(decoder->env, val, curr);
                        break;
                    }

                    case SRL_HDR_NEG_VARINT: {
                        REQUIRE_VERSION(6, "NEG_VARINT");
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        ErlNifUInt64 magnitude;
                        if (!read_varint(decoder, &magnitude) || magnitude == 0 || magnitude > (1ULL << 63)) {
                            result = dec_error(decoder, "Invalid NEG_VARINT");
                            goto done;
                        }
                        val = enif_make_int64(decoder->env, -(ErlNifSInt64) (magnitude - 1) - 1);
                        curr = enif_make_list_cell(decoder->env, val, curr);
                        break;
                    }

                    case SRL_HDR_EXTEND: {
                        REQUIRE_VERSION(6, "EXTEND");
                        status_stack_pop(decoder, ST_VALUE);
                        decoder->pos++;
                        if (decoder->pos >= decoder->len) {
                            result = dec_error(decoder, "Truncated EXTEND");
                            goto done;
                        }
                        unsigned char ext = decoder->buffer[decoder->pos++];
                        const char *msg = NULL;
                        if (ext == SRL_EXT_VSTRING_BINARY || ext == SRL_EXT_VSTRING_UTF8) {
                            /* a Perl version string: keep its string value */
                            msg = read_vstring(decoder, ext, &val);
                        } else if (ext == SRL_EXT_UNDEF_DEADLY) {
                            val = decoder->atoms->atom_undefined;
                        } else if (ext == SRL_EXT_DECLARE) {
                            msg = "Sereal declaration outside the document prefix";
                        } else {
                            msg = "Unknown Sereal EXTEND tag";
                        }
                        if (msg != NULL) {
                            result = dec_error(decoder, msg);
                            goto done;
                        }
                        curr = enif_make_list_cell(decoder->env, val, curr);
                        break;
                    }

                    case SRL_HDR_PAD:
                        debug_print("PAD - ignored, d->pos = %d\n", decoder->pos);
                        decoder->pos++;
                        break;
                        
                    default:
                        result = dec_error(decoder, "invalid_sereal");
                        goto done;
                    }
                }
                break;

        default:
            result = dec_error(decoder, "Invalid internal state");
            goto done;
        }

    }

    if(dec_current(decoder) != ST_DONE) {
        result = dec_error(decoder, "Truncated Sereal");

    } else {
        result = val;
    }

done:
    consume_timeslice(env, decoder->pos - start, decoder->bytes_per_iter);
    return result;
}

//TODO:  UInt64 isn't a good mapping for varint, should find another one
ErlNifUInt64 srl_read_varint_int64_nocheck(Decoder *decoder) {

    ErlNifUInt64 result = 0;
    unsigned     lshift = 0;

    while (decoder->buffer[decoder->pos] & 0x80) {
        result |= ((ErlNifUInt64)(decoder->buffer[decoder->pos] & 0x7F) << lshift);
        lshift += 7;
        decoder->pos++;
    }

    result |= ((ErlNifUInt64)(decoder->buffer[decoder->pos]) << lshift);
    decoder->pos++;
    
    return result;
}


