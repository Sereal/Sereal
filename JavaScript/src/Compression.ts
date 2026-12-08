"use strict";

namespace Sereal {
    declare var module: any;

    export class Compression {
        static DEFAULT_MAX_SIZE = 256 * 1024 * 1024;
        private static native = typeof module !== "undefined" && typeof module.require === "function"
            ? module.require("zlib") : null;

        static checkSize(length: number, limit: number) {
            if (length > limit)
                throw new SerealException("uncompressed body length exceeds maxUncompressedSize " + limit);
        }

        static deflate(data: Uint8Array): Uint8Array {
            if (Compression.native)
                return Compression.native.deflateSync(data);
            if (typeof Zlib === "undefined")
                throw new SerealException("zlib encoding requires the bundled zlib.js");
            return new Zlib.Deflate(data).compress();
        }

        static inflate(data: Uint8Array, size: number, limit: number): Uint8Array {
            Compression.checkSize(size, limit);
            // A DEFLATE copy emits at most 258 bytes and costs at least two bits.
            if (!size || size > 1032 * data.length)
                throw new SerealException("impossible zlib body length");
            if (Compression.native) {
                var result = Compression.native.inflateSync(data, { maxOutputLength: size, info: true });
                if (result.buffer.length !== size || result.engine.bytesWritten !== data.length)
                    throw new SerealException("zlib stream length mismatch");
                return result.buffer;
            }
            if (typeof Zlib === "undefined" || !Zlib.Inflate.decompressBounded)
                throw new SerealException("zlib decoding requires the bundled zlib.js");
            return Zlib.Inflate.decompressBounded(data, size);
        }

        static zstdCompress(data: Uint8Array): Uint8Array {
            if (!Compression.native || !Compression.native.zstdCompressSync)
                throw new SerealException("Zstd requires Node.js with native Zstd support");
            return Compression.native.zstdCompressSync(data, { pledgedSrcSize: data.length });
        }

        static zstdDecompress(data: Uint8Array, limit: number): Uint8Array {
            if (!Compression.native || !Compression.native.zstdDecompressSync)
                throw new SerealException("Zstd requires Node.js with native Zstd support");
            var size = Compression.zstdFrameSize(data, limit);
            var params = {};
            params[Compression.native.constants.ZSTD_d_windowLogMax] =
                Math.min(31, Math.max(10, Math.ceil(Math.log(limit) / Math.LN2)));
            var body = Compression.native.zstdDecompressSync(data, { maxOutputLength: size, params: params });
            if (body.length !== size)
                throw new SerealException("Zstd frame content size mismatch");
            return body;
        }

        private static zstdFrameSize(data: Uint8Array, limit: number): number {
            if (data.length < 6 || data[0] !== 0x28 || data[1] !== 0xb5 || data[2] !== 0x2f || data[3] !== 0xfd)
                throw new SerealException("invalid Zstd frame header");
            var flags = data[4];
            var singleSegment = (flags & 32) !== 0;
            var sizeBytes = [singleSegment ? 1 : 0, 2, 4, 8][flags >>> 6];
            var dictBytes = [0, 1, 2, 4][flags & 3];
            var pos = 5 + (singleSegment ? 0 : 1) + dictBytes;
            if (!sizeBytes || pos + sizeBytes > data.length)
                throw new SerealException("missing Zstd frame content size");
            var size = sizeBytes === 2 ? 256 : 0;
            for (var i = 0; i < sizeBytes; i++)
                size += data[pos++] * Math.pow(256, i);
            Compression.checkSize(size, limit);
            if (!size)
                throw new SerealException("empty Zstd body");

            // Node accepts concatenated frames. Sereal frames one body with one content size.
            var header: number;
            do {
                if (pos + 3 > data.length)
                    throw new SerealException("truncated Zstd block header");
                header = data[pos] | (data[pos + 1] << 8) | (data[pos + 2] << 16);
                pos += 3;
                var blockType = (header >>> 1) & 3;
                if (blockType === 3)
                    throw new SerealException("reserved Zstd block type");
                pos += blockType === 1 ? 1 : header >>> 3;
            } while (!(header & 1));
            if (flags & 4)
                pos += 4;
            if (pos !== data.length)
                throw new SerealException("Zstd frame length mismatch");
            return size;
        }
    }

    if (typeof module !== "undefined" && module.exports)
        module.exports = Sereal;
}
