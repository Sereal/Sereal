#ifndef SRL_COMPRESS_H_
#define SRL_COMPRESS_H_

#include "srl_buffer.h"
#include "srl_inline.h"
#include "srl_protocol.h"
#include "srl_buffer_types.h"

/* WARNING: This is different from the protocol bit SRL_PROTOCOL_ENCODING_SNAPPY
 *          and SRL_PROTOCOL_ENCODING_ZLIB in that it's a flag indicating that
 *          we want to use Snappy or Zlib.
 *
 * DO NOT CHANGE THIS WITHOUT REVIEWING THE BITS IN srl_encoder.h and etc.
 */

#define SRL_F_COMPRESS_SNAPPY                   0x00040UL
#define SRL_F_COMPRESS_SNAPPY_INCREMENTAL       0x00080UL
#define SRL_F_COMPRESS_ZLIB                     0x00100UL
#define SRL_F_COMPRESS_ZSTD                     0x40000UL
/* WARNING: IF ADDING NEW COMPRESSION MAKE SURE THAT NEW CONSTANT DOES NOT
 *          COLLIDE WITH CONSTANTS IN srl_encoder.h!
 */

#define SRL_F_COMPRESS_FLAGS_MASK               (SRL_F_COMPRESS_SNAPPY | \
                                                 SRL_F_COMPRESS_SNAPPY_INCREMENTAL | \
                                                 SRL_F_COMPRESS_ZLIB | \
                                                 SRL_F_COMPRESS_ZSTD)

#if defined(HAVE_CSNAPPY)
#include <csnappy.h>
#else
#include "snappy/csnappy_compress.c"
#endif

#if defined(HAVE_MINIZ)
#include <miniz.h>
#else
#include "miniz.h"
#endif

#if defined(HAVE_ZSTD)
#include <zstd.h>
#else
#include "zstd/zstd.h"
#endif

/* Include the space reserved for the compressed-length varints. Compute in
 * a wide type because both bundled Snappy and miniz can wrap their 32-bit
 * bounds. Perl defines U64 for extensions only on 64-bit-IV builds, and
 * older 32-bit Windows configs leave out HAS_LONG_LONG, so use the quad
 * type perl reports there. */
#if !defined(HAS_LONG_LONG) && defined(HAS_QUAD)
typedef U64TYPE srl_compress_bound_t;
#else
typedef unsigned long long srl_compress_bound_t;
#endif

SRL_STATIC_INLINE srl_compress_bound_t
srl_compress_bound(STRLEN source_len, U32 compress_flags)
{
    const srl_compress_bound_t len = (srl_compress_bound_t)source_len;

    if (compress_flags & (SRL_F_COMPRESS_SNAPPY | SRL_F_COMPRESS_SNAPPY_INCREMENTAL)) {
        return 32 + len + len / 6
            + ((compress_flags & SRL_F_COMPRESS_SNAPPY_INCREMENTAL) ? SRL_MAX_VARINT_LENGTH : 0);
    } else if (!(compress_flags & SRL_F_COMPRESS_ZSTD)) {
        /* Mirror miniz's two bounds in a wide type, and allow an external
         * miniz implementation to return a larger bound. */
        const srl_compress_bound_t bound1 = 128 + (len * 110) / 100;
        const srl_compress_bound_t bound2 = 128 + len + ((len / (31 * 1024)) + 1) * 5;
        const srl_compress_bound_t miniz_bound =
            (srl_compress_bound_t)mz_compressBound((mz_ulong)source_len);
        const srl_compress_bound_t bound = bound1 > bound2 ? bound1 : bound2;
        return (bound > miniz_bound ? bound : miniz_bound) + 2 * SRL_MAX_VARINT_LENGTH;
    }
    return 0; /* zstd uses a size_t bound and has no 32-bit output limit */
}

/* Update a varint anywhere in the output stream with defined start and end
 * positions. This can produce non-canonical varints and is useful for filling
 * pre-allocated varints. */
SRL_STATIC_INLINE void
srl_update_varint_from_to(pTHX_ unsigned char *varint_start, unsigned char *varint_end, UV number)
{
    while (number >= 0x80) {                      /* while we are larger than 7 bits long */
        *varint_start++ = (number & 0x7f) | 0x80; /* write out the least significant 7 bits, set the high bit */
        number = number >> 7;                     /* shift off the 7 least significant bits */
    }

    /* if it is the same size we can use a canonical varint */
    if ( varint_start == varint_end ) {
        *varint_start = number;                   /* encode the last 7 bits without the high bit being set */
    } else {
        /* if not we produce a non-canonical varint, basically we stuff
         * 0 bits (via 0x80) into the "tail" of the varint, until we can
         * stick in a null to terminate the sequence. This means that the
         * varint is effectively "self-padding", and we only need special
         * logic in the encoder - a decoder will happily process a non-canonical
         * varint with no problem */
        *varint_start++ = (number & 0x7f) | 0x80;
        while ( varint_start < varint_end )
            *varint_start++ = 0x80;
        *varint_start= 0;
    }
}

/* Lazy working buffer alloc */
SRL_STATIC_INLINE void
srl_init_snappy_workmem(pTHX_ void **workmem)
{
    /* Lazy working buffer alloc */
    if (expect_false(*workmem == NULL)) {
        /* Cleaned up automatically by the cleanup handler */
        Newx(*workmem, CSNAPPY_WORKMEM_BYTES, char);
        if (*workmem == NULL)
            croak("Out of memory!");
    }
}

/* Destroy working buffer */
SRL_STATIC_INLINE void
srl_destroy_snappy_workmem(pTHX_ void *workmem)
{
    Safefree(workmem);
}

SRL_STATIC_INLINE U8
srl_get_compression_header_flag(const U32 compress_flags)
{
    if (compress_flags & SRL_F_COMPRESS_SNAPPY) {
        return SRL_PROTOCOL_ENCODING_SNAPPY;
    } else if (compress_flags & SRL_F_COMPRESS_SNAPPY_INCREMENTAL) {
        return SRL_PROTOCOL_ENCODING_SNAPPY_INCREMENTAL;
    } else if (compress_flags & SRL_F_COMPRESS_ZLIB) {
        return SRL_PROTOCOL_ENCODING_ZLIB;
    } else if (compress_flags & SRL_F_COMPRESS_ZSTD) {
        return SRL_PROTOCOL_ENCODING_ZSTD;
    } else {
        return SRL_PROTOCOL_ENCODING_RAW;
    }
}

/* Sets the compression header flag */
SRL_STATIC_INLINE void
srl_set_compression_header_flag(srl_buffer_t *buf, const U32 compress_flags)
{
    /* sizeof(const char *) includes a count of \0 */
    srl_buffer_char *flags_and_version_byte = buf->start + sizeof(SRL_MAGIC_STRING) - 1;
    *flags_and_version_byte |= srl_get_compression_header_flag(compress_flags);
}

/* Resets the compression header flag to OFF.
 * Obviously requires that a Sereal header was already written to the
 * encoder's output buffer. */
SRL_STATIC_INLINE void
srl_reset_compression_header_flag(srl_buffer_t *buf)
{
    /* sizeof(const char *) includes a count of \0 */
    srl_buffer_char *flags_and_version_byte = buf->start + sizeof(SRL_MAGIC_STRING) - 1;

    /* disable snappy flag in header */
    *flags_and_version_byte = SRL_PROTOCOL_ENCODING_RAW |
                              (*flags_and_version_byte & SRL_PROTOCOL_VERSION_MASK);
}

/* Cap payload size for retaining a ZSTD_CCtx so an occasional huge packet
 * does not pin multi-MB compression tables on a reusable encoder. */
#define SRL_ZSTD_CCTX_REUSE_MAX_LEN (512 * 1024)

/* Compress body with one of available compressors (zlib, zstd, snappy).
 * The function sets/resets compression bits at version byte.
 * The caller has to adjust buf->body_pos by calling SRL_UPDATE_BODY_POS
 * right after exiting from srl_compress_body.
 */

SRL_STATIC_INLINE void
srl_compress_body_ctx(pTHX_ srl_buffer_t *buf, STRLEN sereal_header_length,
                      const U32 compress_flags, const int compress_level,
                      void **workmem, void **zstd_cctx)
{
    const int is_traditional_snappy = compress_flags & SRL_F_COMPRESS_SNAPPY;
    const int is_incremental_snappy = compress_flags & SRL_F_COMPRESS_SNAPPY_INCREMENTAL;
    const int is_zstd = compress_flags & SRL_F_COMPRESS_ZSTD;
    const int is_zlib = !is_traditional_snappy && !is_incremental_snappy && !is_zstd;

    size_t uncompressed_body_length = BUF_POS_OFS(buf) - sereal_header_length;
    size_t compressed_body_length;
    size_t dst_capacity;
    srl_buffer_char *varint_start = NULL;
    srl_buffer_char *varint_end = NULL;
    srl_buffer_t old_buf;

    DEBUG_ASSERT_BUF_SANE(buf);

    if (uncompressed_body_length > (size_t)U32_MAX
        || srl_compress_bound(uncompressed_body_length, compress_flags) > U32_MAX) {
        warn("disabling compression as buffer is too large!");
        srl_reset_compression_header_flag(buf);
        return;
    }

    /* Get estimated compressed payload length */
    if (is_incremental_snappy || is_traditional_snappy) {
        compressed_body_length = (size_t)srl_compress_bound(uncompressed_body_length, compress_flags);
    } else if (is_zstd) {
        compressed_body_length = ZSTD_compressBound(uncompressed_body_length);
        if (compressed_body_length > (size_t)~(size_t)0 - SRL_MAX_VARINT_LENGTH)
            croak("Compressed Sereal packet is too large");
        compressed_body_length += SRL_MAX_VARINT_LENGTH; /* will have to embed compressed packet length as varint */
    } else {
        compressed_body_length = (size_t)srl_compress_bound(uncompressed_body_length, compress_flags);
    }

    if (sereal_header_length >= (STRLEN)~(STRLEN)0 - compressed_body_length)
        croak("Compressed Sereal packet is too large");

    /* Back up old buffer and allocate new one with correct size */
    srl_buf_copy_buffer(aTHX_ buf, &old_buf);
    if (expect_false(srl_buf_init_buffer(aTHX_ buf, sereal_header_length + compressed_body_length + 1) != 0)) {
        srl_buf_swap_buffer(aTHX_ buf, &old_buf);
        srl_buf_free_buffer(aTHX_ &old_buf);
        croak("Out of memory");
    }

    /* Copy Sereal header */
    Copy(old_buf.start, buf->pos, sereal_header_length, char);
    buf->pos += sereal_header_length;

    /* Embed uncompressed packet length if Zlib */
    if (is_zlib) srl_buf_cat_varint_nocheck(aTHX_ buf, 0, uncompressed_body_length);

    /* Embed compressed packet length if incr. Snappy, Zlib or Zstd*/
    if (is_incremental_snappy || is_zlib || is_zstd) {
        varint_start = buf->pos;
        srl_buf_cat_varint_nocheck(aTHX_ buf, 0, compressed_body_length);
        varint_end = buf->pos - 1;
    }

    assert(BUF_SPACE(buf) >= 0);
    dst_capacity = (size_t)BUF_SPACE(buf);

    if (is_incremental_snappy || is_traditional_snappy) {
        uint32_t len = (uint32_t) dst_capacity;
        srl_init_snappy_workmem(aTHX_ workmem);

        csnappy_compress((char*) (old_buf.start + sereal_header_length), (uint32_t) uncompressed_body_length,
                         (char*) buf->pos, &len, *workmem, CSNAPPY_WORKMEM_BYTES_POWER_OF_TWO);

        compressed_body_length = (size_t) len;
    } else if (is_zstd) {
        size_t code;

        if (zstd_cctx != NULL
                && uncompressed_body_length <= (size_t)SRL_ZSTD_CCTX_REUSE_MAX_LEN) {
            if (expect_false(*zstd_cctx == NULL)) {
                *zstd_cctx = (void *)ZSTD_createCCtx();
                if (expect_false(*zstd_cctx == NULL)) {
                    srl_buf_swap_buffer(aTHX_ buf, &old_buf);
                    srl_buf_free_buffer(aTHX_ &old_buf);
                    croak("Out of memory allocating Zstd compression context");
                }
            }
            code = ZSTD_compressCCtx((ZSTD_CCtx *)*zstd_cctx,
                                     (void *)buf->pos, dst_capacity,
                                     (const void *)(old_buf.start + sereal_header_length),
                                     uncompressed_body_length, compress_level);
        } else {
            code = ZSTD_compress((void *)buf->pos, dst_capacity,
                                 (const void *)(old_buf.start + sereal_header_length),
                                 uncompressed_body_length, compress_level);
        }

        if (ZSTD_isError(code)) {
            srl_buf_swap_buffer(aTHX_ buf, &old_buf);
            srl_buf_free_buffer(aTHX_ &old_buf);
            croak("Zstd compression failed: %s", ZSTD_getErrorName(code));
        }
        compressed_body_length = code;
    } else if (is_zlib) {
        mz_ulong dl = (mz_ulong) dst_capacity;
        int status = mz_compress2(
            buf->pos,
            &dl,
            old_buf.start + sereal_header_length,
            (mz_ulong) uncompressed_body_length,
            compress_level
        );

        if (status != Z_OK) {
            srl_buf_swap_buffer(aTHX_ buf, &old_buf);
            srl_buf_free_buffer(aTHX_ &old_buf);
            croak("Zlib compression failed with error %d", status);
        }
        compressed_body_length = (size_t) dl;
    }

    assert(compressed_body_length != 0);

    /* If compression didn't help, swap back to old, uncompressed buffer */
    if (compressed_body_length >= uncompressed_body_length) {
        /* swap in old, uncompressed buffer */
        srl_buf_swap_buffer(aTHX_ buf, &old_buf);
        /* disable compression flag */
        srl_reset_compression_header_flag(buf);
    } else { /* go ahead with Snappy and do final fixups */
        /* overwrite the max size varint with the real size of the compressed data */
        if (varint_start)
            srl_update_varint_from_to(aTHX_ varint_start, varint_end, compressed_body_length);

        buf->pos += compressed_body_length;

        /* enable compression flag */
        srl_set_compression_header_flag(buf, compress_flags);
    }

    srl_buf_free_buffer(aTHX_ &old_buf);
    DEBUG_ASSERT_BUF_SANE(buf);
}

SRL_STATIC_INLINE void
srl_compress_body(pTHX_ srl_buffer_t *buf, STRLEN sereal_header_length,
                  const U32 compress_flags, const int compress_level, void **workmem)
{
    srl_compress_body_ctx(aTHX_ buf, sereal_header_length, compress_flags, compress_level, workmem, NULL);
}

#endif
