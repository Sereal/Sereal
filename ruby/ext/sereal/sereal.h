#ifndef _MAIN_H
#define _MAIN_H
#include <ruby.h>
#include <ruby/encoding.h>
#include <ruby/io.h>
#include <ruby/st.h>
#include <string.h>     /* memcpy,memset */
#include "proto.h"
#include <stdint.h>
typedef uint64_t u64;
typedef uint32_t u32;
typedef uint16_t u16;
typedef uint8_t  u8;
typedef struct _sereal          sereal_t;

#ifndef __GNUC__
#define __builtin_expect(a,b) a
#endif
#define likely(x)      __builtin_expect(!!(x), 1)
#define unlikely(x)    __builtin_expect(!!(x), 0)
#define SRL_MAX_VARINT_LENGTH 11
#define TRUE 1
#define FALSE 0
#define MAX_RECURSION_DEPTH 100
#define COPY(src,dst,len) memcpy((dst),(src),len)
#define ZERO(src,len) memset((src),0,len)

#define is_ascii_string(str) (rb_enc_str_coderange(str) == ENC_CODERANGE_7BIT)
#define THRESH(x,min,max) ((x) >= (min) && (x) <= (max))

#define IS_SHORT_BINARY(t) THRESH(t,SRL_HDR_SHORT_BINARY_LOW,SRL_HDR_SHORT_BINARY_HIGH)
#define IS_ARRAYREF(t) THRESH(t,SRL_HDR_ARRAYREF_LOW,SRL_HDR_ARRAYREF_HIGH)
#define IS_HASHREF(t) THRESH(t,SRL_HDR_HASHREF_LOW,SRL_HDR_HASHREF_HIGH)
#define IS_STRING(t) ((t) == SRL_HDR_STR_UTF8 || (t) == SRL_HDR_BINARY || IS_SHORT_BINARY((t)))


#ifdef ONIGURUMA_H
#define IGNORECASE ONIG_OPTION_IGNORECASE
#define MULTILINE ONIG_OPTION_MULTILINE
#define EXTENDED ONIG_OPTION_EXTEND
#else
#define IGNORECASE RE_OPTION_IGNORECASE
#define MULTILINE RE_OPTION_MULTILINE
#define EXTENDED RE_OPTION_EXTENDED
#endif

#define FORMAT(fmt,arg...) fmt " %s()\n",##arg,__func__
#define E(fmt,arg...) fprintf(stderr,FORMAT(fmt,##arg))
#define D(fmt,arg...) printf(FORMAT(fmt,##arg))
#define SD(s,fmt,arg...)                                                \
    do {                                                                \
        if (s->flags & __DEBUG) {                                       \
            u32 i;                                                      \
            for (i = 0; i < s->level; i++) {                            \
                printf(" ");                                            \
            }                                                           \
            D(fmt " { p: %u, s: %u, l: %u, h: %u } ",##arg,s->pos,s->size,s->level,s->hdr_end); \
        }                                                               \
    } while(0);

/* format the message first: its arguments may read the state s_destroy frees */
#define s_raise(what,ex,arg...)         \
do {                                    \
    SD(s,"s_raise");                    \
    VALUE __msg = rb_sprintf(arg);      \
    s_destroy(what);                    \
    rb_exc_raise(rb_exc_new_str(ex,__msg)); \
} while(0);

struct _sereal {
    u8 *data;
    u32 size;
    u32 pos;
    u32 rsize;
    u32 level;
    u8 flags;
    u8 expect;
    u8 paranoid;
    u32 copy_depth;  /* container COPYs being expanded */
    u64 copy_values; /* values they have produced */
    u64 copy_limit;  /* most values they may produce */
    u8 version;     /* protocol version being read or written */
    u32 body_start; /* first offset after the v7 declaration prefix */
    int64_t offset_base;
    u32 track_pos;
    VALUE tracked;
    VALUE copy;
    u32 hdr_end;
    int fd;
    struct buffer {
        u8 data[BUFSIZ];
        u32 pos;
        u32 size;
    } buffer;
};

VALUE method_sereal_encode(VALUE self, VALUE args);
VALUE method_sereal_decode(VALUE self, VALUE payload);
extern ID FREEZE;
extern ID THAW;
extern ID TO_SRL;
extern ID SEREAL;
extern ID ID_CLASS;
extern ID ID_VALUE;
extern VALUE Sereal;
extern VALUE SerealPerlObject;

#define S_RECURSE_INC(s)                                            \
    do {                                                            \
        if((s)->level++ > MAX_RECURSION_DEPTH)                      \
            s_raise((s),rb_eArgError,                               \
                    "max recursion depth reached: %d (level: %d)",  \
                    MAX_RECURSION_DEPTH, s->level);                 \
    } while(0);

#define S_RECURSE_DEC(s) ((s)->level--)
#ifndef HAVE_RB_INTERN_STR
#define rb_intern_str(string) SYM2ID(rb_str_intern(string))
#endif
#ifndef HAVE_RB_SYM_TO_S
#define rb_sym_to_s(object) rb_funcall(object,rb_intern("to_s"),0)
#endif
#ifndef HAVE_RB_HASH_CLEAR
#define rb_hash_clear(object) rb_funcall(object,rb_intern("clear"),0)
#endif
#define __RAW           0
#define __SNAPPY        1
#define __SNAPPY_INCR   2
#define __ZLIB          3       /* decoder only: document type 3 */
#define __ZSTD          5       /* decoder only: document type 4 (4 is __REF) */
#define __REF           4
#define __DEBUG         8
#define __NOT_MINE      16
#define __STREAM        32
#define __THAW          64
#define __COPY          128
#define __ARGUMENT_FLAGS (__DEBUG|__THAW|__REF|__COPY)

#define __MIN_SIZE      6
#endif
