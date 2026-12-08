#include "sereal.h"
#undef s_raise
#define s_raise(what,ex,arg...) rb_exc_raise(rb_exc_new_str(ex,rb_sprintf(arg)))
#include "buffer.h"
#include "encode.h"
#include "checksum.h"
#include "snappy/csnappy_compress.c"
#ifdef SRL_RB_HAVE_ZLIB
#include <zlib.h>
#endif
#ifdef SRL_RB_HAVE_ZSTD
#include <zstd.h>
#endif
#define W_SIZE 32
#if T_FIXNUM > W_SIZE
	#define W_SIZE T_FIXNUM
#elif T_BIGNUM > W_SIZE
	#define W_SIZE T_BIGNUM
#elif T_FLOAT > W_SIZE
	#define W_SIZE T_FLOAT
#elif T_OBJECT > W_SIZE
	#define W_SIZE T_OBJECT
#elif T_REGEXP > W_SIZE
	#define W_SIZE T_REGEXP
#elif T_STRING > W_SIZE
	#define W_SIZE T_STRING
#elif T_ARRAY > W_SIZE
	#define W_SIZE T_ARRAY
#elif T_HASH > W_SIZE
	#define W_SIZE T_HASH
#elif T_SYMBOL > W_SIZE
	#define W_SIZE T_SYMBOL
#elif T_TRUE > W_SIZE
	#define W_SIZE T_TRUE
#elif T_FALSE > W_SIZE
	#define W_SIZE T_FALSE
#elif T_NIL > W_SIZE
	#define W_SIZE T_NIL
#elif T_DATA > W_SIZE
    #define W_SIZE T_DATA
#endif
#define COMPLEX(object)                         \
    (TYPE(object) == T_ARRAY  ||                \
     TYPE(object) == T_HASH   ||                \
     TYPE(object) == T_SYMBOL ||                \
     TYPE(object) == T_OBJECT ||                \
     TYPE(object) == T_STRING ||                \
     TYPE(object) == T_DATA)

/* function pointer array */
void (*WRITER[W_SIZE])(sereal_t *,VALUE);

static void rb_object_to_sereal(sereal_t *s, VALUE object);
static void s_append_varint(sereal_t *s,u64 n);
static void s_append_hdr_with_varint(sereal_t *s,u8 hdr, u64 n);
static void s_append_zigzag(sereal_t *s,long long n);
static void s_append_string(sereal_t *s, VALUE object);
static void s_append_array(sereal_t *s, VALUE object);
static void s_append_hash(sereal_t *s, VALUE object);
static void s_append_symbol(sereal_t *s, VALUE object);
static void s_append_object(sereal_t *s, VALUE object);
static void s_append_regexp(sereal_t *s, VALUE object);
static void s_append_bignum(sereal_t *s, VALUE object);
static void s_append_fixnum(sereal_t *s, VALUE object);
static void s_append_double(sereal_t *s, VALUE object);
static void s_append_true(sereal_t *s, VALUE object);
static void s_append_false(sereal_t *s, VALUE object);
static void s_append_nil(sereal_t *s, VALUE object);
static void s_default_writer(sereal_t *s, VALUE object);

void s_init_writers(void) {
    u32 i;
    for (i = 0; i < sizeof(WRITER)/sizeof(WRITER[0]); i++)
        WRITER[i] = s_default_writer;

    WRITER[T_FIXNUM] = s_append_fixnum;
    WRITER[T_BIGNUM] = s_append_bignum;
    WRITER[T_FLOAT]  = s_append_double;
    WRITER[T_OBJECT] = s_append_object;
    WRITER[T_REGEXP] = s_append_regexp;
    WRITER[T_STRING] = s_append_string;
    WRITER[T_ARRAY]  = s_append_array;
    WRITER[T_HASH]   = s_append_hash;
    WRITER[T_SYMBOL] = s_append_symbol;
    WRITER[T_TRUE]   = s_append_true;
    WRITER[T_FALSE]  = s_append_false;
    WRITER[T_NIL]    = s_append_nil;
    WRITER[T_DATA]   = s_append_object;
}

static void s_default_writer(sereal_t *s, VALUE object) {
    s_raise(s,rb_eTypeError, "invalid type for input %s",rb_obj_classname(object));
}

static inline void s_append_varint(sereal_t *s,u64 n) {
    s_prepare(s,SRL_MAX_VARINT_LENGTH+1);
    while (likely(n >= 0x80)) {
        s->data[s->size++] = (n & 0x7f) | 0x80;
        n = n >> 7;
    }
    s->data[s->size++] = n;
    s->pos = s->size;
}

static inline void s_append_hdr_with_varint(sereal_t *s,u8 hdr, u64 n) {
    s_append_u8(s,hdr);
    s_append_varint(s,n);
}

static inline void s_append_zigzag(sereal_t *s,long long n) {
    if (s->version >= 7)
        s_append_hdr_with_varint(s,SRL_HDR_NEG_VARINT,(u64) 0 - (u64) n);
    else
        s_append_hdr_with_varint(s,SRL_HDR_ZIGZAG,((u64) n << 1) ^ (u64) (n >> 63));
}

static void s_append_string(sereal_t *s, VALUE object) {
    int binary;
    if (s->version >= 7) {
        binary = rb_enc_get(object) == rb_ascii8bit_encoding();
        if (!binary) {
            if (rb_enc_get(object) != rb_utf8_encoding())
                object = rb_str_encode(object,rb_enc_from_encoding(rb_utf8_encoding()),0,Qnil);
            if (rb_enc_str_coderange(object) == ENC_CODERANGE_BROKEN)
                s_raise(s,rb_eEncodingError,"invalid UTF-8 string");
        }
    } else {
        binary = is_ascii_string(object);
    }
    if ((unsigned long) RSTRING_LEN(object) > UINT32_MAX)
        s_raise(s,rb_eRangeError,"string exceeds the supported size");
    u32 len = (u32) RSTRING_LEN(object);
    if (binary) {
        if (likely(len < SRL_MASK_SHORT_BINARY_LEN)) {
            s_append_u8(s,SRL_HDR_SHORT_BINARY_LOW | (u8)len);
        } else {
            s_append_hdr_with_varint(s,SRL_HDR_BINARY,len); 
        }
    } else {
        s_append_hdr_with_varint(s,SRL_HDR_STR_UTF8,len);
    }
    s_append(s,(u8 *)RSTRING_PTR(object),len);
}

#define REF_THRESH(thresh,low,high)                     \
    do {                                                \
        if (unlikely(len < (thresh)))                   \
            s_append_u8(s, low | (u8) len);             \
        else                                            \
            s_append_hdr_with_varint(s,high,len);       \
    } while(0);

static void s_append_array(sereal_t *s, VALUE object) {
    u32 i,len = RARRAY_LEN(object);
    if (s->version >= 7) {
        s_append_u8(s,SRL_HDR_REFN);
        s_append_hdr_with_varint(s,SRL_HDR_ARRAY,len);
    } else {
        REF_THRESH(SRL_MASK_ARRAYREF_COUNT,SRL_HDR_ARRAYREF,SRL_HDR_ARRAY);
    }

    for (i = 0; i < len; i++)
        rb_object_to_sereal(s,rb_ary_entry(object,i));
}


int s_hash_foreach(VALUE key, VALUE value, VALUE sereal_t_object) {
    if (unlikely(key == Qundef))
        return ST_CONTINUE;
    sereal_t *s = (sereal_t *) sereal_t_object;
    if (s->version >= 7) {
        if (TYPE(key) == T_SYMBOL)
            key = rb_sym_to_s(key);
        else if (TYPE(key) != T_STRING)
            s_raise(s,rb_eTypeError,"protocol v7 hash keys must be strings or symbols");
        s_append_string(s,key);
    } else {
        rb_object_to_sereal(s,key);
    }
    rb_object_to_sereal(s,value);
    return ST_CONTINUE;
}
static void s_append_hash(sereal_t *s, VALUE object) {
    u32 len = RHASH_SIZE(object);
    if (s->version >= 7) {
        s_append_u8(s,SRL_HDR_REFN);
        s_append_hdr_with_varint(s,SRL_HDR_HASH,len);
    } else {
        REF_THRESH(SRL_MASK_HASHREF_COUNT,SRL_HDR_HASHREF,SRL_HDR_HASH);
    }
    rb_hash_foreach(object, s_hash_foreach, (VALUE) s);
}
#undef REF_THRESH

/* 
	convert symbols to strings
*/
static void s_append_symbol(sereal_t *s, VALUE object) {
    s_append_string(s,rb_sym_to_s(object));
}

static void s_append_copy(sereal_t *s, u8 tag,VALUE object) {
    u32 pos = NUM2UINT(object);
    s_append_hdr_with_varint(s,tag,pos - s->hdr_end + 1);
}

static VALUE s_copy_or_keep_in_mind(sereal_t *s, VALUE object, u8 offset) {
    if (likely(s->copy == Qnil))
        return Qnil;

    VALUE table = s->copy;
    if (s->version >= 7) {
        /* Ruby considers ASCII text and binary strings with the same bytes equal. */
        int binary = TYPE(object) == T_STRING && rb_enc_get(object) == rb_ascii8bit_encoding();
        table = rb_ary_entry(table,binary);
    }
    VALUE stored_position = rb_hash_lookup(table,object);
    if (unlikely(stored_position == Qnil))
        rb_hash_aset(table,object,UINT2NUM(s->pos + offset));
    return stored_position;
}


/*
        try to FREEZE the object so it can be THAW-ed at decode time
        if not possible (no Sereal::THAW argument or object does not
        repsond to FREEZE), just call object.to_srl and serialize the
        result
*/
static void s_append_object(sereal_t *s, VALUE object) {
    if (s->flags & __THAW && rb_obj_respond_to(object,FREEZE,0)) {
        VALUE klass = rb_class_path(CLASS_OF(object));
        // keep in mind with offset + 1
        // because of the SRL_HDR_OBJECT_FREEZE header taking 1 byte
        // and we want to point to the next string
        VALUE copy = s->version >= 7 ? Qnil : s_copy_or_keep_in_mind(s,klass,1);
        if (copy != Qnil) {
            s_append_copy(s,SRL_HDR_OBJECTV_FREEZE,copy);
        } else {
            s_append_u8(s,SRL_HDR_OBJECT_FREEZE);
            s_append_string(s,klass);
        }
        VALUE frozen = rb_funcall(object,FREEZE,1,ID2SYM(SEREAL));
        if (TYPE(frozen) != T_ARRAY)
            s_raise(s,rb_eTypeError,"Sereal spec requires FREEZE to return array instead %s",rb_obj_classname(frozen));

        // REFN + ARRAY
        s_append_u8(s,SRL_HDR_REFN);
        s_append_hdr_with_varint(s,SRL_HDR_ARRAY,RARRAY_LEN(frozen));
        int i;
        for (i = 0; i < RARRAY_LEN(frozen); i++)
            rb_object_to_sereal(s,rb_ary_entry(frozen,i));

    } else {
        rb_object_to_sereal(s,rb_funcall(object,TO_SRL,0));
    }
}


// <PATTERN-STR-TAG> <MODIFIERS-STR-TAG>
static void s_append_regexp(sereal_t *s, VALUE object) {
    s_append_u8(s,SRL_HDR_REGEXP);
    rb_encoding *enc = rb_enc_get(object);
    VALUE pattern;
#ifndef RREGEXP_SRC_PTR
    VALUE string = RREGEXP_SRC(object);
    pattern = rb_enc_str_new(RSTRING_PTR(string),RSTRING_LEN(string),enc);
#else
    pattern = rb_enc_str_new(RREGEXP_SRC_PTR(object),RREGEXP_SRC_LEN(object), enc);
#endif
    s_append_string(s,pattern);

    /* Ruby's ^ and $ always match at line breaks, which is Perl's m, and
     * Ruby's MULTILINE (dot matches newline) is Perl's s. */
    int flags = rb_reg_options(object);
    VALUE f = rb_str_new("m",1);
    if (flags & MULTILINE)
        rb_str_cat(f,"s",1);
    if (flags & IGNORECASE)
        rb_str_cat(f,"i",1);
    if (flags & EXTENDED)
        rb_str_cat(f,"x",1);
    s_append_string(s,f);
}

#define I_APPEND(_v,_unsigned)                                          \
do {                                                                    \
    if (likely(_v >= 0)) {                                              \
            if (unlikely(_v < 16))                                      \
                s_append_u8(s,SRL_HDR_POS_LOW | (u8) _v);               \
            else                                                        \
                s_append_hdr_with_varint(s,SRL_HDR_VARINT,(u64)_v);     \
    } else {                                                            \
        if (unlikely(!_unsigned && _v > -17))                           \
            s_append_u8(s,SRL_HDR_NEG_LOW | ((u8) _v + 32));            \
        else                                                            \
            s_append_zigzag(s,_v);                                      \
    }                                                                   \
} while(0)

static void s_append_fixnum(sereal_t *s, VALUE object) {
    long long v = likely(FIXNUM_P(object)) ? FIX2LONG(object) : NUM2LL(object);
    I_APPEND(v,0);
}

static void s_append_bignum(sereal_t *s, VALUE object) {
    if (likely(RBIGNUM_POSITIVE_P(object))) {
        unsigned long long uv = rb_big2ull(object);
        I_APPEND(uv,1);
    } else {
        long long v = rb_big2ll(object);
        I_APPEND(v,0);
    }
}
#undef I_APPEND

static void s_append_double(sereal_t *s, VALUE object) {
    double d = NUM2DBL(object);
    s_append_u8(s,SRL_HDR_DOUBLE);
    if (s->version >= 7) {
        u64 bits;
        u8 data[8];
        COPY(&d,&bits,sizeof(bits));
        for (u32 i = 0; i < sizeof(data); i++)
            data[i] = (u8) (bits >> (i * 8));
        s_append(s,data,sizeof(data));
    } else {
        s_append(s,&d,sizeof(d));
    }
}
static void s_append_true(sereal_t *s, VALUE object) {
    s_append_u8(s,SRL_HDR_TRUE);
}
static void s_append_false(sereal_t *s, VALUE object) {
    s_append_u8(s,SRL_HDR_FALSE);
}
static void s_append_nil(sereal_t *s, VALUE object) {
    s_append_u8(s,SRL_HDR_UNDEF);
}

static void s_append_reference(sereal_t *s, u8 tag, VALUE object) {
    u32 pos = NUM2UINT(object);
    s_append_hdr_with_varint(s,tag,pos - s->hdr_end + 1);
    s_set_flag_at_pos(s,pos,SRL_HDR_TRACK_FLAG);
}

/* writer function pointers */
static void rb_object_to_sereal(sereal_t *s, VALUE object) {
    S_RECURSE_INC(s);
    u32 pos = s->pos;
    int type = TYPE(object);
    int aggregate = type == T_ARRAY || type == T_HASH;
    int string = type == T_STRING || type == T_SYMBOL;
    if (s->version >= 7 ? (aggregate || string) : COMPLEX(object)) {
        VALUE stored;
        if (s->tracked != Qnil) {
            VALUE id = rb_obj_id(object);
            stored = rb_hash_lookup(s->tracked,id);
            if (stored != Qnil) {
                s_append_reference(s,s->version >= 7 && string ? SRL_HDR_ALIAS : SRL_HDR_REFP,stored);
                goto out;
            }
            rb_hash_aset(s->tracked,id,UINT2NUM(pos + (s->version >= 7 && aggregate)));
        }
        if (string) {
            stored = s_copy_or_keep_in_mind(s,object,0);
            if (stored != Qnil) {
                s_append_copy(s,SRL_HDR_COPY,stored);
                goto out;
            }
        }
    }

    (*WRITER[TYPE(object)])(s,object);
out:
    S_RECURSE_DEC(s);
}

// https://github.com/Sereal/Sereal/blob/master/Perl/Encoder/srl_encoder.c#L623
void fixup_varint_from_to(u8 *varint_start, u8 *varint_end, u32 number) {
    while (number >= 0x80) {
        *varint_start++ = (number & 0x7f) | 0x80;
        number = number >> 7;
    }
    if ( varint_start == varint_end ) {
        *varint_start = number;
    } else {
        *varint_start++ = (number & 0x7f) | 0x80;
        while ( varint_start < varint_end )
            *varint_start++ = 0x80;
        *varint_start= 0;
    }
}

struct s_encode_args {
    sereal_t *s;
    VALUE payload;
    u8 do_compress;
    int use_checksum;
    u8 checksum_type;
    u8 checksum_key[16];
};

static void s_append_string_varint(VALUE string, u32 value) {
    char bytes[5];
    unsigned int length = 0;
    while (value >= 128) {
        bytes[length++] = (char) ((value & 127) | 128);
        value >>= 7;
    }
    bytes[length++] = (char) value;
    rb_str_cat(string,bytes,length);
}

static VALUE s_compress_v7(sereal_t *s, u8 codec, u32 header_len) {
    u32 body_len = s->size - header_len;
    const u8 *body = s->data + header_len;
    VALUE compressed = Qnil;
    size_t written = 0;
    if (codec == __ZLIB) {
#ifdef SRL_RB_HAVE_ZLIB
        uLongf capacity = compressBound(body_len);
        if (capacity > LONG_MAX)
            s_raise(s,rb_eRangeError,"document too large for zlib compression");
        compressed = rb_str_new(NULL,(long) capacity);
        int rc = compress2((Bytef *) RSTRING_PTR(compressed),&capacity,body,body_len,Z_DEFAULT_COMPRESSION);
        if (rc != Z_OK)
            s_raise(s,rb_eTypeError,"zlib compression failed (error %d)",rc);
        written = capacity;
#else
        s_raise(s,rb_eTypeError,"zlib compression is not supported: built without zlib");
#endif
    } else {
#ifdef SRL_RB_HAVE_ZSTD
        size_t capacity = ZSTD_compressBound(body_len);
        if (ZSTD_isError(capacity) || capacity > LONG_MAX)
            s_raise(s,rb_eRangeError,"document too large for Zstd compression");
        compressed = rb_str_new(NULL,(long) capacity);
        written = ZSTD_compress(RSTRING_PTR(compressed),capacity,body,body_len,ZSTD_CLEVEL_DEFAULT);
        if (ZSTD_isError(written))
            s_raise(s,rb_eTypeError,"Zstd compression failed (%s)",ZSTD_getErrorName(written));
#else
        s_raise(s,rb_eTypeError,"Zstd compression is not supported: built without libzstd");
#endif
    }
    if (written > UINT32_MAX)
        s_raise(s,rb_eRangeError,"compressed document exceeds the supported size");

    VALUE result = rb_str_new((char *) s->data,header_len);
    if (codec == __ZLIB)
        s_append_string_varint(result,body_len);
    s_append_string_varint(result,(u32) written);
    rb_str_set_len(compressed,(long) written);
    rb_str_append(result,compressed);
    return result;
}

static VALUE s_encode_packet(struct s_encode_args *args) {
    sereal_t *s = args->s;
    u8 do_compress = args->do_compress;
    u8 version = s->version;
    if (s->flags & __REF)
        s_init_tracker(s);

    if (s->flags & __COPY)
        s_init_copy(s);

    switch(do_compress) {
        case __SNAPPY:
            version |= SRL_PROTOCOL_ENCODING_SNAPPY;
            break;
        case __SNAPPY_INCR:
            version |= SRL_PROTOCOL_ENCODING_SNAPPY_INCR;
            break;
        case __ZLIB:
            version |= SRL_PROTOCOL_ENCODING_ZLIB;
            break;
        case __ZSTD:
            version |= SRL_PROTOCOL_ENCODING_ZSTD;
            break;
        case __RAW:
        default:
            version |= SRL_PROTOCOL_ENCODING_RAW;
    }

    s_append(s,s->version >= 7 ? "=\xF3rl" : SRL_MAGIC_STRING,4);
    s_append_u8(s,version);
    s_append_u8(s,0x0);
    u32 s_header_len = s->pos;

    // serialize
    s->hdr_end = s->pos;
    rb_object_to_sereal(s,args->payload);

    if (do_compress == __ZLIB || do_compress == __ZSTD)
        return s_compress_v7(s,do_compress,s_header_len);

    // compress
    if (do_compress) {
        u8 *compressed;
        u32 compressed_len_varint = 0;
        u32 s_body_len = s->size - s_header_len;
        u32 compressed_len = csnappy_max_compressed_length(s_body_len);

        if (do_compress == __SNAPPY_INCR) {
            u32 varint_start = s->pos;
            s_append_varint(s,compressed_len);
            compressed_len_varint = s->pos - varint_start;
        }

        u32 prefix_len = s_header_len + compressed_len_varint;
        if (compressed_len < s_body_len || compressed_len > UINT32_MAX - prefix_len)
            s_raise(s,rb_eRangeError,"document too large for Snappy compression");
        u8 *working_buf = s_alloc_or_raise(s,CSNAPPY_WORKMEM_BYTES);
        compressed = malloc(prefix_len + compressed_len);
        if (!compressed) {
            free(working_buf);
            s_raise(s,rb_eNoMemError,"cannot allocate Snappy output");
        }
        COPY(s->data,compressed,s_header_len);
        csnappy_compress((char *)s->data + s_header_len,
                         s_body_len,
                         (char *)compressed + prefix_len,
                         &compressed_len,
                         working_buf,
                         CSNAPPY_WORKMEM_BYTES_POWER_OF_TWO);

        free(working_buf);
        if (compressed_len == 0) {
            free(compressed);
            s_raise(s,rb_eTypeError,"failed to compress");
        }
        if (compressed_len_varint)
            fixup_varint_from_to(compressed + s_header_len,compressed + prefix_len - 1,compressed_len);
        free(s->data);
        s->data = compressed;
        s->size = compressed_len + prefix_len;
        s->pos = s->size;
    }
    return rb_str_new((char *) s->data,s->size);
}

static VALUE s_encode(VALUE opaque) {
    struct s_encode_args *args = (struct s_encode_args *) opaque;
    VALUE packet = s_encode_packet(args);
    if (!args->use_checksum)
        return packet;

    long header_len = args->s->hdr_end;
    long payload_len = RSTRING_LEN(packet) - header_len;
    if ((unsigned long) payload_len > UINT32_MAX)
        rb_raise(rb_eRangeError,"checksummed payload exceeds the supported size");
    VALUE result = rb_str_new(RSTRING_PTR(packet),header_len);
    u8 *header = (u8 *) RSTRING_PTR(result);
    header[4] |= SRL_PROTOCOL_ENCODING_CHECKSUM;
    u8 tag[16] = {0};
    u8 fields[] = {args->checksum_type,(u8) s_checksum_length(args->checksum_type)};
    rb_str_cat(result,(const char *) fields,sizeof(fields));
    size_t tag_start = RSTRING_LEN(result);
    rb_str_cat(result,(const char *) tag,fields[1]);
    s_append_string_varint(result,(u32) payload_len);
    rb_str_cat(result,RSTRING_PTR(packet) + header_len,payload_len);
    s_checksum(args->checksum_key,args->checksum_type,(const u8 *) RSTRING_PTR(result),
               RSTRING_LEN(result),tag_start,tag);
    memcpy(RSTRING_PTR(result) + tag_start,tag,fields[1]);
    RB_GC_GUARD(packet);
    return result;
}

static VALUE s_encode_ensure(VALUE opaque) {
    s_destroy(((struct s_encode_args *) opaque)->s);
    return Qnil;
}

VALUE method_sereal_encode(VALUE self, VALUE args) {
    long argc = RARRAY_LEN(args);
    if (argc < 1 || argc > 3)
        rb_raise(rb_eArgError,"expected an object, optional flags and optional protocol");

    int version = SRL_PROTOCOL_VERSION;
    VALUE compression = Qundef;
    struct s_encode_args a = {0};
    a.checksum_type = 2;
    VALUE last = rb_ary_entry(args,argc - 1);
    if (argc > 1 && TYPE(last) == T_HASH) {
        VALUE protocol = rb_hash_lookup2(last,ID2SYM(rb_intern("protocol")),Qundef);
        compression = rb_hash_lookup2(last,ID2SYM(rb_intern("compression")),Qundef);
        VALUE key = rb_hash_lookup2(last,ID2SYM(rb_intern("checksum_key")),Qundef);
        VALUE type = rb_hash_lookup2(last,ID2SYM(rb_intern("checksum_type")),Qundef);
        VALUE policy = rb_hash_lookup2(last,ID2SYM(rb_intern("checksum_policy")),Qundef);
        unsigned int minimum = s_required_checksum_mode(s_parse_checksum_policy(policy));
        a.use_checksum = s_copy_checksum_key(key,a.checksum_key);
        if (minimum && !a.use_checksum)
            rb_raise(rb_eArgError,"checksum_policy requires a checksum_key");
        if (type != Qundef) {
            if (!a.use_checksum || TYPE(type) != T_FIXNUM || FIX2LONG(type) < 0 || FIX2LONG(type) > 2)
                rb_raise(rb_eArgError,"checksum_type requires a checksum_key and must be 0, 1 or 2");
            a.checksum_type = (u8) FIX2LONG(type);
        }
        if (a.checksum_type + 1U < minimum)
            rb_raise(rb_eArgError,"checksum_policy requires checksum mode v%u or higher",minimum);
        if (RHASH_SIZE(last) != (size_t) ((protocol != Qundef) + (compression != Qundef) +
                                          (key != Qundef) + (type != Qundef) + (policy != Qundef)))
            rb_raise(rb_eArgError,"unknown Sereal encoder option");
        if (protocol != Qundef) {
            if (protocol != INT2FIX(2) && protocol != INT2FIX(7))
                rb_raise(rb_eArgError,"protocol must be 2 or 7");
            version = FIX2INT(protocol);
        }
        argc--;
    }
    if (a.use_checksum && version != 7)
        rb_raise(rb_eArgError,"keyed checksums require protocol: 7");
    if (argc > 2)
        rb_raise(rb_eArgError,"expected a protocol options hash");

    VALUE flags = argc == 2 ? rb_ary_entry(args,1) : Qfalse;
    u8 options = TYPE(flags) == T_FIXNUM ? (u8) FIX2LONG(flags) : (flags == Qtrue ? __SNAPPY : __RAW);
    u8 do_compress = options & ~__ARGUMENT_FLAGS;
    if (do_compress > __SNAPPY_INCR || (version >= 7 && do_compress == __SNAPPY && !a.use_checksum))
        rb_raise(rb_eArgError,"unsupported compression for protocol version %d",version);
    if (compression != Qundef) {
        if (do_compress != __RAW)
            rb_raise(rb_eArgError,"select compression through flags or the compression option");
        if (compression == ID2SYM(rb_intern("raw")))
            do_compress = __RAW;
        else if (compression == ID2SYM(rb_intern("snappy")))
            do_compress = __SNAPPY_INCR;
        else if (version >= 7 && compression == ID2SYM(rb_intern("zlib")))
            do_compress = __ZLIB;
        else if (version >= 7 && compression == ID2SYM(rb_intern("zstd")))
            do_compress = __ZSTD;
        else
            rb_raise(rb_eArgError,"unsupported compression for protocol version %d",version);
    }

    sereal_t *s = s_create();
    s->version = (u8) version;
    s->flags = options & __ARGUMENT_FLAGS;
    a.s = s;
    a.payload = rb_ary_entry(args,0);
    a.do_compress = do_compress;
    return rb_ensure(s_encode,(VALUE) &a,s_encode_ensure,(VALUE) &a);
}
