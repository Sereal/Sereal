#include "sereal.h"
/* the decoder state is freed by the rb_ensure handler in method_sereal_decode,
   so raising must leave it alone */
#undef s_raise
#define s_raise(what,ex,arg...)         \
do {                                    \
    rb_exc_raise(rb_exc_new_str(ex,rb_sprintf(arg))); \
} while(0);
#include "buffer.h"
#include "decode.h"
#include "checksum.h"
#include "float128.h"
#include "snappy/csnappy_decompress.c"
/* extconf.rb defines these when the library and its header are found */
#ifdef SRL_RB_HAVE_ZLIB
#include <zlib.h>
#endif
#ifdef SRL_RB_HAVE_ZSTD
#include <zstd.h>
#endif

/* tags and document types that a protocol version does not define are invalid */
#define S_REQUIRE_VERSION(s,min,what)                                   \
    do {                                                                \
        if ((s)->version < (min))                                       \
            s_raise((s),rb_eTypeError,"%s requires protocol version %d or later (document is version %d)", \
                    (what),(min),(s)->version);                          \
    } while(0)

static inline u32 s_le32(const u8 *p) {
    return (u32) p[0] | ((u32) p[1] << 8) | ((u32) p[2] << 16) | ((u32) p[3] << 24);
}

static inline u64 s_le64(const u8 *p) {
    return (u64) s_le32(p) | ((u64) s_le32(p + 4) << 32);
}

static inline int s_host_is_little_endian(void) {
    const u16 probe = 1;
    return *(const u8 *) &probe == 1;
}

static VALUE s_default_reader(sereal_t *s, u8 tag) {
    s_raise(s,rb_eTypeError,"unsupported tag %d [ 0x%x ]",tag,tag);
    return Qnil;
}

/* VARINT */
static u64 s_get_varint_bang(sereal_t *s) {
    u64 value = 0;
    for (unsigned int shift = 0; shift <= 63; shift += 7) {
        u8 byte = s_get_u8_bang(s);
        if (shift == 63 && byte > 1)
            s_raise(s,rb_eTypeError,"varint too big");
        value |= ((u64) (byte & 0x7f)) << shift;
        if (!(byte & 0x80))
            return value;
    }
    s_raise(s,rb_eTypeError,"varint too big");
    return 0;
}

/* ZIGZAG */
static VALUE s_read_zigzag(sereal_t *s, u8 tag) {
    signed long long z = 0;
    u64 v = s_get_varint_bang(s);
    z = (v >> 1) ^ -(v & 0x01);
    return LL2NUM(z);
}

/* VARINT */
static VALUE s_read_varint(sereal_t *s, u8 tag) {
    return ULL2NUM(s_get_varint_bang(s));
}

/* FLOAT: v7 fixes the wire order to little endian, earlier versions are native */
static VALUE s_read_float(sereal_t *s, u8 tag) {
    if (s->version >= 7) {
        u32 bits = s_le32(s_get_p_req_inclusive(s,4));
        float f;
        COPY(&bits,&f,sizeof(f));
        s->pos += 4;
        return DBL2NUM(f);
    }
    return DBL2NUM(s_get_float_bang(s));
}

/* DOUBLE: v7 fixes the wire order to little endian, earlier versions are native */
static VALUE s_read_double(sereal_t *s, u8 tag) {
    if (s->version >= 7) {
        u64 bits = s_le64(s_get_p_req_inclusive(s,8));
        double d;
        COPY(&bits,&d,sizeof(d));
        s->pos += 8;
        return DBL2NUM(d);
    }
    return DBL2NUM(s_get_double_bang(s));
}

/* LONG DOUBLE: v1-v6 hold an undeclared native C long double, which is read
   as this platform's long double. A v7 LONG_DOUBLE is native storage tied to
   a declaration; Ruby has no such type, so it is rejected. */
static VALUE s_read_long_double(sereal_t *s, u8 tag) {
    if (s->version >= 7)
        s_raise(s,rb_eTypeError,"native LONG_DOUBLE values are not supported in protocol version 7 documents");
    return DBL2NUM((double) s_get_long_double_bang(s));
}

/* FLOAT_128: IEEE binary128, little endian in v7 and native order in v5/v6,
   rounded to the nearest double */
static VALUE s_read_float_128(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,5,"FLOAT_128");
    const u8 *p = s_get_p_req_inclusive(s,16);
    u64 hi, lo;
    if (s->version >= 7 || s_host_is_little_endian()) {
        lo = s_le64(p);
        hi = s_le64(p + 8);
    } else {
        u64 w[2];
        COPY(p,w,sizeof(w));
        hi = w[0];
        lo = w[1];
    }
    s->pos += 16;
    return DBL2NUM(srl_binary128_to_double(hi,lo));
}

/* NEG_VARINT: the magnitude of a negative integer, at most 2**63 */
static VALUE s_read_neg_varint(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,6,"NEG_VARINT");
    u64 magnitude = s_get_varint_bang(s);
    if (magnitude == 0 || magnitude > (1ULL << 63))
        s_raise(s,rb_eTypeError,"invalid NEG_VARINT magnitude %" PRIu64,magnitude);
    if (magnitude == (1ULL << 63))
        return LL2NUM(INT64_MIN);
    return LL2NUM(-(long long) magnitude);
}

/* POS */
static VALUE s_read_small_positive_int(sereal_t *s, u8 tag) {
    return INT2FIX(tag);
}

/* NEG */
static VALUE s_read_small_negative_int(sereal_t *s, u8 tag) {
    return INT2FIX(tag - 32);
}

/* ARRAY */
static inline VALUE s_read_array_with_len(sereal_t *s, u64 len) {
    // every element takes at least one byte, so the count can not exceed what is left
    if (!(s->flags & __STREAM) && (s->pos > s->size || len > s->size - s->pos))
        s_raise(s,rb_eRangeError,"array count %" PRIu64 " exceeds the remaining %u bytes",
                len,s->size - s->pos);
    VALUE arr = rb_ary_new_capa((s->flags & __STREAM) ? 0 : (long) len);
    if (s->track_pos) {
        s_init_tracker(s);
        rb_hash_aset(s->tracked,UINT2NUM(s->track_pos),arr);
    }
    u64 i;
    for (i = 0; i < len; i++)
        rb_ary_push(arr,sereal_to_rb_object(s));
    return arr;
}

/* ARRAY */ 
static VALUE s_read_array(sereal_t *s,u8 tag) {
    return s_read_array_with_len(s,s_get_varint_bang(s));
}

/* ARRAY */ 
static VALUE s_read_arrayref(sereal_t *s, u8 tag) {
    return s_read_array_with_len(s,tag & SRL_MASK_ARRAYREF_COUNT);       
}

/* HASH */ 
static inline VALUE s_read_hash_with_len(sereal_t *s, u64 len) {
    if (!(s->flags & __STREAM) && (s->pos > s->size || len > (s->size - s->pos) / 2))
        s_raise(s,rb_eRangeError,"hash count exceeds the remaining bytes");
    VALUE hash = rb_hash_new();
    if (s->track_pos) {
        s_init_tracker(s);
        rb_hash_aset(s->tracked,UINT2NUM(s->track_pos),hash);
    }
    u64 i;
    for (i = 0; i < len; i++) {
        VALUE key = sereal_to_rb_object(s);
        VALUE value = sereal_to_rb_object(s);
        rb_hash_aset(hash,key,value);
    }
    return hash;
}

/* HASH */ 
static VALUE s_read_hash(sereal_t *s, u8 tag) {
    return s_read_hash_with_len(s,s_get_varint_bang(s));
}

/* HASH */ 
static VALUE s_read_hashref(sereal_t *s, u8 tag) {
    return s_read_hash_with_len(s,tag  & SRL_MASK_HASHREF_COUNT);
}

static VALUE s_read_rb_string_bang(sereal_t *s,u8 t) {
    u32 len = 0;
    VALUE string;
// len - 1: we also use the current byte, similar to u32,float.. casts
// the length is bounds checked at full width before it is narrowed
#define RETURN_STRING(fx_l,fx_gen)              \
    do {                                        \
        u64 len64 = fx_l;                       \
        char *ptr = (char *) (len64 == 0 ? 0 : s_get_p_req_inclusive(s,len64)); \
        len       = (u32) len64;                \
        string    = fx_gen;                     \
        s_shift_position_bang(s,len);           \
        return string;                          \
    } while(0);

    if (t == SRL_HDR_STR_UTF8) {
        RETURN_STRING(s_get_varint_bang(s),
                  rb_enc_str_new(ptr,len,
                  rb_utf8_encoding()));
    } else if (t == SRL_HDR_BINARY) {
        RETURN_STRING(s_get_varint_bang(s),
                  rb_str_new(ptr,len));
    } else if (IS_SHORT_BINARY(t)) {
        RETURN_STRING((t & SRL_MASK_SHORT_BINARY_LEN),
                  rb_str_new(ptr, len));
    }
#undef RETURN_STRING
    s_raise(s,rb_eTypeError, "undefined string type %d",t);
    return Qnil;
}

static VALUE s_read_next_rb_string_bang(sereal_t *s) {
    return s_read_rb_string_bang(s,s_get_u8_bang(s));
}

/* Perl's n modifier makes unnamed groups non-capturing; rewrite each as
 * (?:...) so numbered groups and backreferences count as in Perl. Escapes,
 * bracket classes (POSIX classes included), group conditions and groups
 * that already start with ? or * are copied unchanged. Bytes are scanned one at a time, which
 * is safe for UTF-8 and other ASCII-compatible encodings. */
static VALUE s_perl_no_capture(VALUE pattern) {
    VALUE out = rb_enc_str_new(NULL,0,rb_enc_get(pattern));
    const char *p = RSTRING_PTR(pattern);
    long n = RSTRING_LEN(pattern), i = 0, start = 0;
    while (i < n) {
        char c = p[i];
        if (c == '\\') {
            i += 2;
        } else if (c == '[') {
            i++;
            if (i < n && p[i] == '^') i++;
            if (i < n && p[i] == ']') i++;
            while (i < n && p[i] != ']') {
                if (p[i] == '\\') {
                    i += 2;
                } else if (p[i] == '[' && i + 1 < n && p[i+1] == ':') {
                    long j = i + 2;
                    while (j + 1 < n && !(p[j] == ':' && p[j+1] == ']')) j++;
                    i = j + 1 < n ? j + 2 : i + 1;
                } else {
                    i++;
                }
            }
            i++;
        } else if (c == '(' && i + 2 < n && p[i+1] == '?' && p[i+2] == '(') {
            /* a group condition: its parentheses are not a capture */
            i += 3;
        } else if (c == '(' && (i + 1 >= n || (p[i+1] != '?' && p[i+1] != '*'))) {
            rb_str_cat(out,p + start,i + 1 - start);
            rb_str_cat(out,"?:",2);
            start = ++i;
        } else {
            i++;
        }
    }
    if (start < n)
        rb_str_cat(out,p + start,n - start);
    RB_GC_GUARD(pattern);
    return out;
}

static VALUE s_read_regexp(sereal_t *s, u8 tag) {
    VALUE pattern = s_read_next_rb_string_bang(s);
    VALUE modifiers = s_read_next_rb_string_bang(s);

    /* Map Perl's modifiers to what they mean in Ruby, as closely as Ruby
     * can, and refuse only modifiers Perl itself would not write.
     * - s (dot matches newline) is Ruby's MULTILINE.
     * - m makes ^ and $ match at line breaks, which Ruby always does.
     * - u and a pick Unicode or ASCII rules for \w, \d, \s and POSIX
     *   classes. Ruby's default is ASCII, so u becomes an inline (?u) and
     *   a (or aa) an inline (?a); Perl reads both back unchanged.
     * - n (no capture groups) turns unnamed groups into (?:...).
     * - l (locale), d (default rules) and p (preserve) do not change
     *   which strings match.
     * - xx is x that also ignores blanks inside bracket classes; Ruby has
     *   only x, so a blank in [a b] stays literal. */
    u32 flags = 0;
    int no_capture = 0;
    const char *charset = NULL;
    const char *m = RSTRING_PTR(modifiers);
    long len = RSTRING_LEN(modifiers);
    for (long i = 0; i < len; i++) {
        switch (m[i]) {
        case 'i': flags |= IGNORECASE; break;
        case 's': flags |= MULTILINE; break;
        case 'x': flags |= EXTENDED; break;
        case 'u': charset = "(?u)"; break;
        case 'a': charset = "(?a)"; break;
        case 'n': no_capture = 1; break;
        case 'm': case 'l': case 'd': case 'p': break;
        default:
            if (m[i] >= 0x20 && m[i] < 0x7f)
                s_raise(s,rb_eTypeError,"unknown Perl regexp modifier %c",m[i]);
            s_raise(s,rb_eTypeError,"invalid regexp modifier byte 0x%02x",(u8) m[i]);
        }
    }
    if (no_capture)
        pattern = s_perl_no_capture(pattern);
    if (charset) {
        VALUE prefixed = rb_enc_str_new(charset,4,rb_enc_get(pattern));
        rb_str_append(prefixed,pattern);
        pattern = prefixed;
    }

#ifdef RUBINIUS
    return rb_reg_new(RSTRING_PTR(pattern),RSTRING_LEN(pattern),flags);
#else
    return rb_reg_new_str(pattern,flags);
#endif
}

static VALUE s_read_nil(sereal_t *s, u8 tag) {
    return Qnil;
}

static VALUE s_read_true(sereal_t *s, u8 tag) {
    return Qtrue;
}

static VALUE s_read_false(sereal_t *s, u8 tag) {
    return Qfalse;
}

/* NO and YES are Perl 5.36 booleans; Ruby has a single true and false */
static VALUE s_read_no(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,5,"NO");
    return Qfalse;
}

static VALUE s_read_yes(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,5,"YES");
    return Qtrue;
}

static VALUE s_read_canonical_undef(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,3,"CANONICAL_UNDEF");
    return Qnil;
}

/* Ruby has no weak references: the reference that follows is read as an
   ordinary one */
static VALUE s_read_weaken(sereal_t *s, u8 tag) {
    return sereal_to_rb_object(s);
}

static VALUE s_read_pad(sereal_t *s, u8 tag) {
    /* just skip this byte and go forward */
    return sereal_to_rb_object(s);
}

/* VSTRING-BINARY / VSTRING-UTF8: <LEN-VARINT> <SPELLING>. Ruby has no
   v-string type, so the result is the string value the spelling stands for
   (v1.2.3 is "\x01\x02\x03"), as Perl's string value of the v-string. */
static VALUE s_read_vstring(sereal_t *s, u8 ext) {
    u64 len = s_get_varint_bang(s);
    if (len == 0)
        s_raise(s,rb_eTypeError,"empty v-string spelling");
    const char *p = s_get_p_req_inclusive(s,len);
    VALUE out = rb_str_buf_new((long) (len > 1024 ? 1024 : len));
    int wide = 0;
    u64 i = 0;

    if (p[0] == 'v')
        i++;
    for (;;) {
        /* every component after a dot must start with a digit */
        if (i > 0 && p[i - 1] == '.' && !(i < len && p[i] >= '0' && p[i] <= '9'))
            s_raise(s,rb_eTypeError,"invalid v-string spelling");
        u64 value = 0;  /* decimal digits, underscores ignored, wrapping at 2**64 */
        for (; i < len && ((p[i] >= '0' && p[i] <= '9') || p[i] == '_'); i++)
            if (p[i] != '_')
                value = value * 10 + (u64) (p[i] - '0');
        if (value > 127)
            wide = 1;
        if (ext == SRL_EXT_VSTRING_UTF8) {
            if (value > 0x10FFFF || (value >= 0xD800 && value <= 0xDFFF))
                s_raise(s,rb_eRangeError,"v-string component %" PRIu64 " is not a Unicode scalar value",value);
            char buf[4];
            int n;
            if (value < 0x80) {
                buf[0] = (char) value; n = 1;
            } else if (value < 0x800) {
                buf[0] = (char) (0xC0 | (value >> 6)); buf[1] = (char) (0x80 | (value & 0x3F)); n = 2;
            } else if (value < 0x10000) {
                buf[0] = (char) (0xE0 | (value >> 12)); buf[1] = (char) (0x80 | ((value >> 6) & 0x3F));
                buf[2] = (char) (0x80 | (value & 0x3F)); n = 3;
            } else {
                buf[0] = (char) (0xF0 | (value >> 18)); buf[1] = (char) (0x80 | ((value >> 12) & 0x3F));
                buf[2] = (char) (0x80 | ((value >> 6) & 0x3F)); buf[3] = (char) (0x80 | (value & 0x3F)); n = 4;
            }
            rb_str_cat(out,buf,n);
        } else {
            char c = (char) (value & 0x7F);
            rb_str_cat(out,&c,1);
        }
        if (i == len)
            break;
        if (p[i] != '.')
            s_raise(s,rb_eTypeError,"invalid v-string spelling");
        i++;
    }
    /* the ID must agree with the components: UTF-8 only when one is above 127 */
    if (wide != (ext == SRL_EXT_VSTRING_UTF8))
        s_raise(s,rb_eTypeError,"v-string extended tag %s does not match its components",
                ext == SRL_EXT_VSTRING_UTF8 ? "VSTRING-UTF8" : "VSTRING-BINARY");
    s->pos += len;
    if (ext == SRL_EXT_VSTRING_UTF8)
        rb_enc_associate(out,rb_utf8_encoding());
    return out;
}

static VALUE s_read_extend(sereal_t *s, u8 tag) {
    S_REQUIRE_VERSION(s,6,"EXTEND");
    u8 ext = s_get_u8_bang(s);
    switch (ext) {
        case SRL_EXT_DECLARE:
            S_REQUIRE_VERSION(s,7,"DECLARE");
            s_raise(s,rb_eTypeError,"declaration outside the document prefix");
        case SRL_EXT_VSTRING_BINARY:
        case SRL_EXT_VSTRING_UTF8:
            return s_read_vstring(s,ext);
        case SRL_EXT_UNDEF_DEADLY:
            return Qnil;
        default:
            s_raise(s,rb_eTypeError,"unknown extended tag ID %u",ext);
    }
    return Qnil;
}

static int s_valid_offset(sereal_t *s, u64 offset, u32 tag_pos) {
    return offset >= (u64) (s->body_start - s->offset_base)
        && offset < (u64) (tag_pos - s->offset_base);
}

static VALUE s_read_ref(sereal_t *s, u8 tag) {
    if (s->tracked == Qnil)
        s_raise(s,rb_eArgError,"there are no references stored");
    u32 tag_pos = s->pos - 1;
    u64 off = s_get_varint_bang(s);
    // the referenced item must start before this tag and have been tracked
    VALUE object = Qundef;
    if (s_valid_offset(s,off,tag_pos))
        object = rb_hash_lookup2(s->tracked,UINT2NUM((int64_t) off + s->offset_base + 1),Qundef);
    if (object == Qundef)
        s_raise(s,rb_eArgError,"no tracked item at offset %" PRIu64,off);
    SD(s,"reading reference from offset: %" PRIu64 ", id: %d",off + s->hdr_end,FIX2INT(rb_obj_id(object)));
    return object;
}

// the target must start strictly before the tag that points at it
#define TRAVEL(s,__stored)                                              \
    do {                                                                \
        u32 tag_pos = s->pos - 1;                                       \
        u64 offset = s_get_varint_bang(s);                              \
        if (!s_valid_offset(s,offset,tag_pos))                           \
            s_raise(s,rb_eArgError,"bad offset %" PRIu64 " for tag %d",offset,tag); \
        __stored = s->pos;                                              \
        s->pos = (u32) ((int64_t) offset + s->offset_base);              \
        SD(s,"going back offset: %" PRIu64 ", stored position: %d (tag: %d) new pos: %d",offset,stored_pos,tag,s->pos); \
    } while(0)
#define BACK(s,__stored)                                \
    do {                                                \
        if (__stored > 0) {                             \
            SD(s,"going forward to pos: %d",__stored);  \
            s->pos = __stored;                          \
        }                                               \
    } while(0);


/* Values a document may produce through container COPYs: at least a
 * million, more for a large document. Older Ruby writers used COPY for
 * equal arrays and hashes, and a COPY can name a container that holds
 * COPYs, so a few bytes per level could otherwise double the output. */
#define COPY_VALUES_MIN   (1u << 20)
#define COPY_VALUES_RATIO 16

static VALUE s_read_copy(sereal_t *s, u8 tag) {
    u32 stored_pos = 0;
    TRAVEL(s,stored_pos);
    u32 target_pos = s->pos;
    u8 target = s_get_u8(s) & ~SRL_HDR_TRACK_FLAG;
    VALUE object;
    if (IS_STRING(target)) {
        /* Hand out copies of one string per target: Ruby shares their
         * buffer until one is changed, so repeating a large string costs
         * little memory. */
        VALUE key = UINT2NUM(target_pos);
        if (s->copy == Qnil) {
            /* as for the tracker in s_init_tracker */
            VALUE copy = rb_hash_new();
            s->copy = copy;
            rb_gc_register_address(&s->copy);
            RB_GC_GUARD(copy);
        }
        VALUE cached = rb_hash_lookup2(s->copy,key,Qundef);
        if (cached == Qundef) {
            cached = sereal_to_rb_object(s);
            rb_hash_aset(s->copy,key,cached);
        }
        object = rb_str_dup(cached);
    } else {
        int container = IS_ARRAYREF(target) || IS_HASHREF(target)
                     || target == SRL_HDR_ARRAY || target == SRL_HDR_HASH;
        if (s->paranoid || !container)
            s_raise(s,rb_eTypeError,"invalid COPY target tag %u",target);
        /* The bytes read before an outermost container COPY all belong to
         * this document, unlike s->size when several are concatenated. */
        if (!s->copy_depth) {
            u64 limit = (u64) stored_pos * COPY_VALUES_RATIO;
            if (limit < COPY_VALUES_MIN)
                limit = COPY_VALUES_MIN;
            if (limit > s->copy_limit)
                s->copy_limit = limit;
        }
        s->copy_depth++;
        object = sereal_to_rb_object(s);
        s->copy_depth--;
    }
    BACK(s,stored_pos);
    return object;
}


#define MUST_BE_SOMETHING(__klass,__type)                               \
    if (TYPE(__klass) != __type)                                        \
        s_raise(s,rb_eTypeError,"unexpected object type: %s (expecting: %s(%d) got: %s(%d))",rb_obj_classname(__klass),(__type == T_STRING ? "String" : (__type == T_ARRAY ? "Array" : "_unknown_")),__type, rb_obj_classname(__klass),TYPE(__klass));

static VALUE s_read_perl_object(sereal_t *s, u8 tag) {
    u32 stored_pos = 0;
    if (tag == SRL_HDR_OBJECTV)
        TRAVEL(s,stored_pos);

    VALUE s_klass = sereal_to_rb_object(s);
    BACK(s,stored_pos);
    MUST_BE_SOMETHING(s_klass,T_STRING);

    SD(s,"fetched perl class named: %s",RSTRING_PTR(s_klass));

    VALUE object = sereal_to_rb_object(s);

    /* Perl blesses every regexp into Regexp; a Ruby Regexp says as much */
    if (RSTRING_LEN(s_klass) == 6 && !memcmp(RSTRING_PTR(s_klass),"Regexp",6)
        && rb_obj_is_kind_of(object,rb_cRegexp))
        return object;

    VALUE pobj =  rb_class_new_instance(0,NULL,SerealPerlObject);
    rb_ivar_set(pobj,ID_CLASS,s_klass);
    rb_ivar_set(pobj,ID_VALUE,object);
    return pobj;
}

static VALUE s_read_object_freeze(sereal_t *s, u8 tag) {
    if (!(s->flags & __THAW))
        s_raise(s,rb_eTypeError,"object_freeze received, but decoder is initialized without Sereal::THAW option");

    u32 stored_pos = 0;
    if (tag == SRL_HDR_OBJECTV_FREEZE) {
        TRAVEL(s,stored_pos);
    }
    VALUE s_klass = sereal_to_rb_object(s);
    BACK(s,stored_pos);
    MUST_BE_SOMETHING(s_klass,T_STRING);

    // hash it?
    VALUE klass = rb_path_to_class(s_klass);
    if (!rb_obj_respond_to(klass,THAW,0))
        s_raise(s,rb_eTypeError,"class: %s does not respond to THAW",
                rb_obj_classname(s_klass));

    VALUE object = sereal_to_rb_object(s);
    MUST_BE_SOMETHING(object,T_ARRAY);
    rb_ary_unshift(object,ID2SYM(SEREAL));

    return rb_funcall2(klass,THAW,RARRAY_LEN(object),RARRAY_PTR(object));
}
#undef TRAVEL
#undef BACK

VALUE sereal_to_rb_object(sereal_t *s) {
    u8 t, tracked;
    S_RECURSE_INC(s);
    u32 pos;
    while (s->pos < s->size || (s->flags & __STREAM)) {
        t = s_get_u8_bang(s);
        tracked = (t & SRL_HDR_TRACK_FLAG ? 1 : 0);
        t &= ~SRL_HDR_TRACK_FLAG;

        pos = s->pos;
        s->track_pos = tracked ? pos : 0;

        if (unlikely(s->copy_depth) && ++s->copy_values > s->copy_limit)
            s_raise(s,rb_eArgError,"COPY expands to more than %" PRIu64 " values",s->copy_limit);

        VALUE decoded = (*READERS[t])(s,t);

        if (unlikely(tracked)) {
            s_init_tracker(s);
            SD(s,"tracking object of class: %s(id: %d) at position: %d",rb_obj_classname(decoded),FIX2INT(rb_obj_id(decoded)),pos);
            VALUE v_pos = INT2FIX(pos);
            if (rb_hash_lookup(s->tracked,v_pos) == Qnil)
                rb_hash_aset(s->tracked,INT2FIX(pos),decoded);
        }

        SD(s,"object: %s: %s",rb_obj_classname(decoded),RSTRING_PTR(rb_funcall(decoded,rb_intern("to_s"),0)));
        S_RECURSE_DEC(s);
        return decoded;
    }
    s_raise(s,rb_eArgError,"bad packet, or broken decoder");
    return Qnil;
}

/* v7 bodies start with zero or more declarations. Only a LONG_DOUBLE
   declaration is defined. Ruby can not read native LONG_DOUBLE values, so
   a declaration is only validated: a document that declares a recognized
   format but holds no LONG_DOUBLE value still decodes. Opaque formats and
   unknown kinds are rejected. */
static void s_read_declarations(sereal_t *s) {
    int seen = 0;
    // peek one byte at a time: in a stream, bytes past this document belong to the next one
    while (s_get_u8(s) == (u8) SRL_HDR_EXTEND
           && *(u8 *) s_get_p_at_pos_bang(s,s->pos + 1,0) == SRL_EXT_DECLARE) {
        s->pos += 2;
        u64 len = s_get_varint_bang(s);
        u32 start = s->pos;
        if (len > 0)
            s_get_p_req_inclusive(s,len);
        u64 end = (u64) start + len;
        u64 kind = s_get_varint_bang(s);
        if (s->pos > end)
            s_raise(s,rb_eTypeError,"declaration kind overruns its declared length");
        if (kind != SRL_DECL_LONG_DOUBLE)
            s_raise(s,rb_eTypeError,"unknown declaration kind %" PRIu64,kind);
        if (seen)
            s_raise(s,rb_eTypeError,"duplicate LONG_DOUBLE declaration");
        if (end - s->pos != 2)
            s_raise(s,rb_eTypeError,"invalid LONG_DOUBLE declaration length");
        u8 format = s_get_u8_bang(s);
        u8 native_size = s_get_u8_bang(s);
        if ((format & 0x7f) < 1 || (format & 0x7f) > 4)
            s_raise(s,rb_eTypeError,"LONG_DOUBLE declaration with unidentified format %u is not supported",format);
        if (native_size == 0)
            s_raise(s,rb_eTypeError,"invalid LONG_DOUBLE declaration size 0");
        seen = 1;
    }
    s->body_start = s->pos;
}

struct s_decode_args {
    sereal_t *s;
    VALUE args;
};

static u32 s_read_checksum(sereal_t *s, const u8 *key, s_checksum_policy policy) {
    u8 type = s_get_u8_bang(s);
    size_t expected_len = s_checksum_length(type);
    unsigned int minimum = s_required_checksum_mode(policy);
    if (minimum || policy == S_POLICY_DIE) {
        if (!expected_len)
            s_raise(s,rb_eTypeError,"unsupported checksum type %u",type);
        if (type + 1U < minimum)
            s_raise(s,rb_eTypeError,"checksum_policy requires checksum mode v%u or higher",minimum);
        if (!key)
            s_raise(s,rb_eTypeError,"keyed checksum document requires a checksum_key");
    }

    u64 tag_len = s_get_varint_bang(s);
    if (expected_len && tag_len != expected_len)
        s_raise(s,rb_eTypeError,"invalid checksum length");
    u32 tag_start = s->pos;
    s_get_p_at_pos_bang(s,s->pos,tag_len);
    u64 payload_len = s_get_varint_bang(s);
    if (!payload_len || payload_len > UINT32_MAX - s->pos)
        s_raise(s,rb_eRangeError,"invalid checksummed payload length");
    s_get_p_req_inclusive(s,payload_len);
    u32 packet_end = s->pos + (u32) payload_len;
    if (policy == S_POLICY_IGNORE_WARN)
        rb_warn("ignoring Sereal checksum authentication by request");
    if (policy == S_POLICY_IGNORE || policy == S_POLICY_IGNORE_WARN)
        return packet_end;
    if (policy == S_POLICY_VERIFY_IF_AVAILABLE && (!key || !expected_len)) {
        rb_warn("decoding without authentication: %s",key ? "unsupported checksum type" : "no checksum_key");
        return packet_end;
    }
    u8 tag[16];
    s_checksum(key,type,s->data,packet_end,tag_start,tag);
    volatile u8 difference = 0;
    for (size_t i = 0; i < expected_len; i++)
        difference |= tag[i] ^ s->data[tag_start + i];
    if (difference)
        s_raise(s,rb_eTypeError,"checksum verification failed");
    return packet_end;
}

static u8 *s_alloc_decompressed(sereal_t *s, u64 size, u32 limit) {
    if (size > limit)
        s_raise(s,rb_eRangeError,"uncompressed body length %" PRIu64 " exceeds max_uncompressed_size %u",size,limit);
    return s_alloc_or_raise(s,size ? (u32) size : 1);
}

static VALUE s_decode(VALUE v_args) {
    sereal_t *s = ((struct s_decode_args *) v_args)->s;
    VALUE args = ((struct s_decode_args *) v_args)->args;
    long argc = RARRAY_LEN(args);
    if (argc < 1)
        rb_raise(rb_eArgError,"need at least 1 argument (object)");
    VALUE payload = rb_ary_entry(args,0);

    u8 have_block = rb_block_given_p();
    u8 checksum_key[16];
    int have_key = 0;
    s_checksum_policy policy = S_POLICY_DIE;
    int require_checksum = 0;
    u32 max_uncompressed_size = 256U * 1024 * 1024;
    VALUE options = rb_ary_entry(args,argc - 1);
    if (argc > 1 && TYPE(options) == T_HASH) {
        VALUE key = rb_hash_lookup2(options,ID2SYM(rb_intern("checksum_key")),Qundef);
        VALUE policy_value = rb_hash_lookup2(options,ID2SYM(rb_intern("checksum_policy")),Qundef);
        VALUE required = rb_hash_lookup2(options,ID2SYM(rb_intern("require_checksum")),Qundef);
        VALUE limit = rb_hash_lookup2(options,ID2SYM(rb_intern("max_uncompressed_size")),Qundef);
        VALUE paranoid = rb_hash_lookup2(options,ID2SYM(rb_intern("paranoid")),Qundef);
        if (RHASH_SIZE(options) != (size_t) ((key != Qundef) + (required != Qundef) + (limit != Qundef)
                                             + (policy_value != Qundef) + (paranoid != Qundef)))
            rb_raise(rb_eArgError,"unknown Sereal decoder option");
        if (paranoid != Qundef && paranoid != Qtrue && paranoid != Qfalse)
            rb_raise(rb_eArgError,"paranoid must be true or false");
        s->paranoid = paranoid == Qtrue;
        if (limit == Qnil) {
            max_uncompressed_size = UINT32_MAX;
        } else if (limit != Qundef) {
            if (TYPE(limit) != T_FIXNUM && TYPE(limit) != T_BIGNUM)
                rb_raise(rb_eArgError,"max_uncompressed_size must be an integer or nil");
            long long size = NUM2LL(limit);
            if (size < 0 || size > UINT32_MAX)
                rb_raise(rb_eRangeError,"max_uncompressed_size must fit an unsigned 32-bit integer");
            max_uncompressed_size = (u32) size;
        }
        have_key = s_copy_checksum_key(key,checksum_key);
        if (required != Qundef && required != Qtrue && required != Qfalse)
            rb_raise(rb_eArgError,"require_checksum must be true or false");
        policy = s_parse_checksum_policy(policy_value);
        if (required == Qtrue) {
            if (policy == S_POLICY_IGNORE || policy == S_POLICY_IGNORE_WARN)
                rb_raise(rb_eArgError,"require_checksum conflicts with a policy that ignores checksums");
            if (!s_required_checksum_mode(policy))
                policy = S_POLICY_REQUIRE_V1;
        }
        require_checksum = s_required_checksum_mode(policy) != 0;
        if (require_checksum && !have_key)
            rb_raise(rb_eArgError,"%s needs a checksum_key",required == Qtrue ? "require_checksum" : "checksum_policy");
        argc--;
    }
    if (argc > 2)
        rb_raise(rb_eArgError,"expected data, optional flags and an optional options hash");
    if (argc == 2) {
        VALUE flags = rb_ary_entry(args,1);
        if (flags != Qnil && flags != Qfalse) {
            if (TYPE(flags) == T_FIXNUM)
                s->flags = FIX2LONG(flags) & __ARGUMENT_FLAGS;
            else
                s_raise(s,rb_eArgError,"second argument must be an integer (used only for flags) %s given",rb_obj_classname(flags));
        }
    }
    u64 offset = 0;

    int stream = TYPE(payload) == T_FILE;
    if (stream) {
        if (!have_block)
            s_raise(s,rb_eTypeError,"block is required when reading from a stream")

        rb_io_t *fptr;
        GetOpenFile(payload, fptr);
        s->flags |= __STREAM;
        s->fd = fptr->fd;
        SD(s,"reading strea with fd: %d",s->fd);
    } else if (TYPE(payload) != T_STRING) {
        rb_raise(rb_eTypeError,"can not decode objects of type %s",rb_obj_classname(payload));
    } else {
        /* Ruby callbacks can mutate the caller's string during decoding. */
        payload = rb_str_new_frozen(payload);
    }

again: 
    s->pos = 0;
    s_reset_tracker(s);
    /* COPY targets are positions in one document */
    if (s->copy != Qnil)
        rb_hash_clear(s->copy);
    s->copy_depth = 0;
    s->copy_values = 0;
    s->copy_limit = 0;

    if (stream) {
        s->flags |= __STREAM;
        s->size = 0;
        s->rsize = 0;
        if (s_read_stream(s,__MIN_SIZE) < 0) {
            if (s->size && require_checksum)
                s_raise(s,rb_eTypeError,"incomplete Sereal packet header");
            return Qnil;
        }
    } else {
        u64 remaining = (u64) RSTRING_LEN(payload) - offset;
        if (offset > 0 && (!remaining || (remaining < __MIN_SIZE && !require_checksum)))
            return Qnil;
        if (remaining > UINT32_MAX)
            s_raise(s,rb_eRangeError,"input exceeds the supported size");
        u32 size = (u32) remaining;
        if (size < __MIN_SIZE)
            s_raise(s,rb_eTypeError,"size(%d) is less then min packet size %d, offset: %" PRIu64,size,__MIN_SIZE,offset);

        s->flags |= __NOT_MINE;
        s->data = (u8 *) RSTRING_PTR(payload) + offset;
        s->size = size;
    }

    const u8 *magic = s_get_p_req_inclusive(s,4);
    int high_magic;
    if (memcmp(magic,"=srl",4) == 0)
        high_magic = 0;
    else if (memcmp(magic,"=\xF3rl",4) == 0)
        high_magic = 1;
    else if (memcmp(magic,"=\xC3\xB3r",4) == 0)
        s_raise(s,rb_eTypeError,"invalid header: the document seems to have been UTF-8 encoded")
    else
        s_raise(s,rb_eTypeError,"invalid header: not a Sereal document");
    s->pos += 4;

    u8 version_type = s_get_u8_bang(s);
    u8 version = version_type & SRL_PROTOCOL_VERSION_MASK;
    if (version == 0 || version > SRL_PROTOCOL_VERSION_MAX)
        s_raise(s,rb_eTypeError,"unsupported protocol version %d",version);
    // "=srl" belongs to versions 1 and 2, "=\xF3rl" to version 3 and later
    if (high_magic != (version >= 3))
        s_raise(s,rb_eTypeError,"invalid header: protocol version %d does not use the %s magic string",
                version,high_magic ? "\"=\\xF3rl\"" : "\"=srl\"");
    s->version = version;

    int protected_packet = version_type & SRL_PROTOCOL_ENCODING_CHECKSUM;
    if (protected_packet) {
        if (version < 6)
            s_raise(s,rb_eTypeError,"unsupported document type %d in protocol version %d",version_type >> SRL_PROTOCOL_VERSION_BITS,version);
    } else if (require_checksum) {
        s_raise(s,rb_eTypeError,"a keyed checksum is required");
    }

    u8 is_compressed;
    switch (version_type & SRL_PROTOCOL_ENCODING_BASE_MASK) {
        case SRL_PROTOCOL_ENCODING_RAW:
            is_compressed = __RAW;
            break;
        case SRL_PROTOCOL_ENCODING_SNAPPY:
            // invalid after version 1, but Sereal::SNAPPY has always written it as version 2
            if (version > 2 && !protected_packet)
                s_raise(s,rb_eTypeError,"non-incremental Snappy (document type 1) is only accepted in protocol versions 1 and 2");
            is_compressed = __SNAPPY;
            break;
        case SRL_PROTOCOL_ENCODING_SNAPPY_INCR:
            is_compressed = __SNAPPY_INCR;
            break;
        case SRL_PROTOCOL_ENCODING_ZLIB:
            S_REQUIRE_VERSION(s,3,"zlib compression");
            is_compressed = __ZLIB;
            break;
        case SRL_PROTOCOL_ENCODING_ZSTD:
            S_REQUIRE_VERSION(s,4,"zstd compression");
            is_compressed = __ZSTD;
            break;
        default:
            s_raise(s,rb_eTypeError,"unsupported document type %d",(version_type & SRL_PROTOCOL_ENCODING_MASK) >> SRL_PROTOCOL_VERSION_BITS);
    }

    // skip the header suffix (and any user meta data in it)
    u64 suffix = s_get_varint_bang(s);
    s_get_p_at_pos_bang(s,s->pos,suffix);
    u32 header_size = s->pos;
    if (protected_packet) {
        u32 end = s_read_checksum(s,have_key ? checksum_key : NULL,policy);
        if (!have_block && end != s->size)
            s_raise(s,rb_eTypeError,"data follows the checksummed packet");
        /* The body reader may only see the bytes covered by this tag. */
        s->size = end;
        s->flags &= ~__STREAM;
    }

    SD(s,"initialized (s) with compression type: %d",is_compressed);

    if (is_compressed) {
        u64 uncompressed_len64 = 0;
        u64 compressed_len;

        if (is_compressed == __SNAPPY) {
            if (s->flags & __STREAM)
                s_raise(s,rb_eTypeError,"parsing non incremental compressed objects, from stream of data, is not supported");
            compressed_len = s->size - s->pos;
        } else {
            if (is_compressed == __ZLIB)
                uncompressed_len64 = s_get_varint_bang(s);
            compressed_len = s_get_varint_bang(s);
        }
        if (protected_packet && compressed_len != s->size - s->pos)
            s_raise(s,rb_eTypeError,"checksummed compression framing length mismatch");
        SD(s,"compressed len: %" PRIu64,compressed_len);
        // bounds check (and, for a stream, read) the whole compressed body once
        const char *src = (const char *) s_get_p_req_inclusive(s,compressed_len);
        u8 *uncompressed = NULL;
        u32 uncompressed_len = 0;

        if (is_compressed == __SNAPPY || is_compressed == __SNAPPY_INCR) {
            int snappy_header_len = csnappy_get_uncompressed_length(src,compressed_len,&uncompressed_len);
            if (snappy_header_len == CSNAPPY_E_HEADER_BAD)
                s_raise(s,rb_eTypeError,"invalid snappy header");

            uncompressed = s_alloc_decompressed(s,uncompressed_len,max_uncompressed_size);
            // the stream may end before filling the declared length, so check what was produced
            u32 produced_len = uncompressed_len;
            int done = csnappy_decompress_noheader(src + snappy_header_len,
                                                   compressed_len - snappy_header_len,
                                                   (char *) uncompressed,
                                                   &produced_len) == CSNAPPY_E_OK &&
                       produced_len == uncompressed_len ? 1 : 0;
            if (!done) {
                free(uncompressed); // not owned by s yet, s_destroy would miss it
                s_raise(s,rb_eTypeError, "decompression failed error: %d type: %d, unompressed size: %u compressed size: %" PRIu64,
                                          done,is_compressed,uncompressed_len,compressed_len);
            }
        } else if (is_compressed == __ZLIB) {
#ifdef SRL_RB_HAVE_ZLIB
            // deflate can not expand data by more than about 1032:1
            if (uncompressed_len64 > UINT32_MAX || uncompressed_len64 / 1032 > compressed_len + 64)
                s_raise(s,rb_eRangeError,"zlib body declares %" PRIu64 " uncompressed bytes for %" PRIu64 " compressed bytes",
                        uncompressed_len64,compressed_len);
            uncompressed_len = (u32) uncompressed_len64;
            uncompressed = s_alloc_decompressed(s,uncompressed_len,max_uncompressed_size);
            z_stream inflater = {0};
            inflater.next_in = (Bytef *) src;
            inflater.avail_in = (uInt) compressed_len;
            inflater.next_out = uncompressed;
            inflater.avail_out = uncompressed_len;
            int rc = inflateInit(&inflater);
            if (rc == Z_OK) {
                rc = inflate(&inflater,Z_FINISH);
                inflateEnd(&inflater);
            }
            if (rc != Z_STREAM_END || inflater.total_out != uncompressed_len || inflater.avail_in) {
                free(uncompressed);
                s_raise(s,rb_eTypeError,"zlib decompression failed (error %d, %lu of %u bytes)",
                        rc,(unsigned long) inflater.total_out,uncompressed_len);
            }
#else
            s_raise(s,rb_eTypeError,"zlib compressed documents are not supported: built without zlib");
#endif
        } else {
#ifdef SRL_RB_HAVE_ZSTD
            unsigned long long frame_len = ZSTD_getFrameContentSize(src,(size_t) compressed_len);
            if (frame_len == ZSTD_CONTENTSIZE_UNKNOWN || frame_len == ZSTD_CONTENTSIZE_ERROR)
                s_raise(s,rb_eTypeError,"zstd body has no valid frame content size");
            if (frame_len > UINT32_MAX)
                s_raise(s,rb_eRangeError,"zstd body declares %llu uncompressed bytes",frame_len);
            size_t frame_size = ZSTD_findFrameCompressedSize(src,(size_t) compressed_len);
            if (ZSTD_isError(frame_size) || frame_size != compressed_len)
                s_raise(s,rb_eTypeError,"zstd body must contain exactly one complete frame");
            uncompressed_len = (u32) frame_len;
            uncompressed = s_alloc_decompressed(s,uncompressed_len,max_uncompressed_size);
            size_t rc = ZSTD_decompress(uncompressed,uncompressed_len,src,(size_t) compressed_len);
            if (ZSTD_isError(rc) || rc != uncompressed_len) {
                free(uncompressed);
                s_raise(s,rb_eTypeError,"zstd decompression failed (%s)",
                        ZSTD_isError(rc) ? ZSTD_getErrorName(rc) : "short output");
            }
#else
            s_raise(s,rb_eTypeError,"zstd compressed documents are not supported: built without libzstd");
#endif
        }

        s_free_data_if_not_mine(s);
        s->data = uncompressed;
        s->size = uncompressed_len;
        offset += s->pos + compressed_len;
        s->pos = 0;
        s->flags &= ~(__NOT_MINE | __STREAM);
    }

    s->hdr_end = s->pos;
    // V1 offsets include the header even when only the decompressed body remains.
    s->offset_base = version == 1 ? (int64_t) s->pos - header_size : (int64_t) s->pos - 1;
    SD(s,"header end at %d",s->hdr_end);
    s->body_start = s->hdr_end;
    if (s->version >= 7)
        s_read_declarations(s);
    VALUE result = sereal_to_rb_object(s);
    RB_GC_GUARD(payload);
    if (protected_packet && s->pos != s->size)
        s_raise(s,rb_eTypeError,"checksummed body length mismatch");
    if (!is_compressed)
        offset += s->pos;
    if (have_block) {
        rb_yield(result);
        s_free_data_if_not_mine(s);
        goto again;
    } else {
        if (s->pos < s->size) {
            s_raise(s,rb_eTypeError,"there is still some data left in the buffer, use block read, otherwise we are losing it");
        }
        return result;
    }
}

static VALUE s_decode_ensure(VALUE v_args) {
    s_destroy(((struct s_decode_args *) v_args)->s);
    return Qnil;
}

VALUE method_sereal_decode(VALUE self, VALUE args) {
    struct s_decode_args a = { s_create(), args };
    return rb_ensure(s_decode,(VALUE) &a,s_decode_ensure,(VALUE) &a);
}
