#include "sereal.h"
#include <errno.h>
#include <sys/types.h>
#include <sys/uio.h>
#include <unistd.h>
static inline void s_free_data_if_not_mine(sereal_t *s) {
    if (!(s->flags & __NOT_MINE)) {
        if (s->data)
            free(s->data);
        s->data = NULL;
    }
}

static inline void s_init_tracker(sereal_t *s) {
    if (s->tracked == Qnil) {
        SD(s,"initializing tracker");
        /* Registering can allocate and so collect, and the struct is not
         * a GC root until it returns: the local keeps the hash alive. Only
         * a non-nil slot is registered, which s_destroy relies on. */
        VALUE tracked = rb_hash_new();
        s->tracked = tracked;
        rb_gc_register_address(&s->tracked);
        RB_GC_GUARD(tracked);
    }
}

static inline void s_reset_tracker(sereal_t *s) {
    if (s->tracked != Qnil) {
        rb_hash_clear(s->tracked);
    }
}

static inline void s_init_copy(sereal_t *s) {
    if (s->copy == Qnil) {
        /* as for the tracker */
        VALUE copy = s->version >= 7
            ? rb_ary_new_from_args(2,rb_hash_new(),rb_hash_new())
            : rb_hash_new();
        s->copy = copy;
        rb_gc_register_address(&s->copy);
        RB_GC_GUARD(copy);
    }
}

static inline void s_destroy(sereal_t *s) {
    if (!s)
        return;
    s_reset_tracker(s);
    if (s->tracked != Qnil)
        rb_gc_unregister_address(&s->tracked);

    if (s->copy != Qnil)
        rb_gc_unregister_address(&s->copy);

    s_free_data_if_not_mine(s);
    free(s);
}

static inline void *s_realloc_or_raise(sereal_t *s, void *p, u32 n) {
    u8 *buf = realloc(p,n);
    if (unlikely(!buf))
        s_raise(s,rb_eNoMemError,"memory allocation failure for %d bytes",n);
    return buf;
}

static inline void *s_alloc_or_raise(sereal_t *s,u32 n) {
    return s_realloc_or_raise(s,NULL,n);
}

static inline sereal_t * s_create(void) {
    sereal_t *s = s_alloc_or_raise(NULL,sizeof(*s));
    ZERO(s,sizeof(*s));
    s->tracked = Qnil;
    s->copy = Qnil;
    s->copy_depth = 0;
    s->copy_values = 0;
    s->copy_limit = 0;

    return s;
}

static inline void s_alloc(sereal_t *s, u32 len) {
    if (len > UINT32_MAX - s->size)
        s_raise(s,rb_eRangeError,"buffer exceeds the supported size");
    u32 size = s->size + len;
    if (likely(s->rsize >= size))
        return;
    if (size <= UINT32_MAX - 10240)
        size += 10240;
    u8 *buf = s_realloc_or_raise(s,s->data,size); 
    s->data = buf;
    s->rsize = size;
}
static inline void s_prepare(sereal_t *s, u32 s_len) {
    s_alloc(s,s_len);
}
static inline void s_append(sereal_t *s, void *suffix, u32 s_len) {
    s_alloc(s,s_len);
    COPY(suffix,(s->data + s->size), s_len);
    s->size += s_len;
    s->pos += s_len;
}

static inline void s_append_u8(sereal_t *s,u8 b) {
    s_append(s,&b,sizeof(b));
}

static inline void s_append_u32(sereal_t *s,u32 b) {
    s_append(s,&b,sizeof(b));
}

static inline int s_read_stream(sereal_t *s, u32 end) {
     u32 pos = s->pos;
     while (s->size < end) {
        u32 req = end - s->size;
        u32 left = s->buffer.size - s->buffer.pos;
        if (left == 0) {
            ssize_t rc = read(s->fd,s->buffer.data,BUFSIZ);
            if (rc <= 0)
                return -1;
            s->buffer.size = (u32) rc;
            s->buffer.pos = 0;
            left = (u32) rc;
        }
        left = left > req ? req : left;
        s_append(s,s->buffer.data + s->buffer.pos,left);
        s->buffer.pos += left;
    };
    s->pos = pos;
    return 1;
}

static inline void *s_get_p_at_pos(sereal_t *s, u32 pos,u64 req) {
    // returning s->data[pos], so we just make size count from 0
    // compare against what is left so that pos + req can not wrap
    if (unlikely(pos >= s->size || req >= s->size - pos)) {
        if (unlikely(s->flags & __STREAM)) {
            if (req >= (u64) UINT32_MAX - pos)
                s_raise(s,rb_eRangeError,"stream request for %" PRIu64 " bytes is too big",req);
            if (s_read_stream(s,pos + req + 1) < 0) {
                s_raise(s,rb_eRangeError,"stream request for %" PRIu64 " bytes failed (err: %s)",
                        req,strerror(errno));
            }
        } else {
            u32 size = s->size;
            s_raise(s,rb_eRangeError,"position is out of bounds (%u + %" PRIu64 " >  %u)",pos,req,size);
        }
    }
    return &s->data[pos];
}

static inline void *s_get_p_at_pos_bang(sereal_t *s, u32 pos,u64 req) {
    void *p = s_get_p_at_pos(s,pos,req);
    s->pos += req;
    return p;
}

static inline void *s_end_p(sereal_t *s) {
    return s_get_p_at_pos(s,s->size - 1,0);
}
static inline void *s_get_p_req_inclusive(sereal_t *s, u64 req) {
    return s_get_p_at_pos(s,s->pos,req > 0 ? req - 1 : 0);
}
static inline void *s_get_p_req(sereal_t *s, u64 req) {
    return s_get_p_at_pos(s,s->pos,req);
}
static inline void *s_get_p(sereal_t *s) {
    return s_get_p_at_pos(s,s->pos,0);
}

static inline u8 s_get_u8(sereal_t *s) {
    return *((u8 *) s_get_p(s));
}

static inline u8 s_get_u8_bang(sereal_t *s) {
    u8 r = s_get_u8(s);
    s->pos++;
    return r;
}

/* the input has no alignment, so copy multi byte values out instead of dereferencing */
static inline u32 s_get_u32_bang(sereal_t *s) {
    u32 r;
    COPY(s_get_p_at_pos(s,s->pos,sizeof(r) - 1),&r,sizeof(r)); /* current position + 3 bytes */
    s->pos += sizeof(r);
    return r;
}

static inline float s_get_float_bang(sereal_t *s) {
    float f;
    COPY(s_get_p_at_pos(s,s->pos,sizeof(f) - 1),&f,sizeof(f));
    s->pos += sizeof(f);
    return f;
}

static inline double s_get_double_bang(sereal_t *s) {
    double d;
    COPY(s_get_p_at_pos(s,s->pos,sizeof(d) - 1),&d,sizeof(d));
    s->pos += sizeof(d);
    return d;
}

static inline long double s_get_long_double_bang(sereal_t *s) {
    long double d;
    COPY(s_get_p_at_pos(s,s->pos,sizeof(d) - 1),&d,sizeof(d));
    s->pos += sizeof(d);
    return d;
}

static inline u32 s_shift_position_bang(sereal_t *s, u32 len) {
    s->pos += len;
    return len;
}

static inline void s_set_flag_at_pos(sereal_t *s, u32 pos, u8 flag) {
    u8 *p = s_get_p_at_pos(s,pos,0);
    *p |= flag;
}
