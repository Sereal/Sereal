"use strict";

namespace Sereal {

    /**
     * Snappy block format (https://github.com/google/snappy/blob/main/format_description.txt):
     * a varint holding the uncompressed length, then literal and copy elements.
     * Sereal frames a block itself, so this has no stream framing or checksums.
     */
    export class Snappy {

        /** A block expands at most about 21 times (a 3 byte copy of 64 bytes); a
         *  larger declared length is refused before anything is allocated. */
        static MAX_EXPANSION = 32;

        static decompress(input: Uint8Array, limit = Compression.DEFAULT_MAX_SIZE): Uint8Array {
            var pos = 0, length = 0, shift = 0, b: number;
            do {
                if (pos >= input.length || shift > 28)
                    throw new SerealException("invalid Snappy length");
                b = input[pos++];
                length += (b & 127) * Math.pow(2, shift);
                shift += 7;
            } while (b >= 128);
            if (length > 0xffffffff || length > (input.length - pos) * Snappy.MAX_EXPANSION + 64)
                throw new SerealException("Snappy length " + length + " is too large for " + input.length + " input bytes");

            Compression.checkSize(length, limit);
            var output = new Uint8Array(length);
            var out = 0;
            while (pos < input.length) {
                var tag = input[pos++];
                var len: number, offset: number;
                switch (tag & 3) {
                    case 0:
                        len = tag >>> 2;
                        if (len >= 60) {
                            var extra = len - 59;
                            if (pos + extra > input.length)
                                throw new SerealException("truncated Snappy literal length");
                            len = 0;
                            for (var i = 0; i < extra; i++)
                                len += input[pos + i] * Math.pow(2, 8 * i);
                            pos += extra;
                        }
                        len += 1;
                        if (len > input.length - pos || len > length - out)
                            throw new SerealException("Snappy literal overruns its input or output");
                        output.set(input.subarray(pos, pos + len), out);
                        pos += len;
                        out += len;
                        continue;
                    case 1:
                        if (pos >= input.length)
                            throw new SerealException("truncated Snappy copy");
                        len = 4 + ((tag >>> 2) & 7);
                        offset = ((tag >>> 5) << 8) | input[pos++];
                        break;
                    case 2:
                        if (pos + 2 > input.length)
                            throw new SerealException("truncated Snappy copy");
                        len = (tag >>> 2) + 1;
                        offset = input[pos] | (input[pos + 1] << 8);
                        pos += 2;
                        break;
                    default:
                        if (pos + 4 > input.length)
                            throw new SerealException("truncated Snappy copy");
                        len = (tag >>> 2) + 1;
                        offset = (input[pos] | (input[pos + 1] << 8) | (input[pos + 2] << 16)) + input[pos + 3] * 16777216;
                        pos += 4;
                }
                if (offset === 0 || offset > out || len > length - out)
                    throw new SerealException("Snappy copy is out of range");
                // the source may overlap the bytes being written, so copy forwards one byte at a time
                for (var j = 0; j < len; j++, out++)
                    output[out] = output[out - offset];
            }
            if (out !== length)
                throw new SerealException("Snappy block produced " + out + " of " + length + " bytes");
            return output;
        }

        static compress(input: Uint8Array): Uint8Array {
            var output: number[] = [];
            Snappy.pushVarint(output, input.length);
            // independent 64 KiB blocks keep every offset within two bytes
            for (var start = 0; start < input.length; start += 65536)
                Snappy.compressBlock(input, start, Math.min(start + 65536, input.length), output);
            return new Uint8Array(output);
        }

        private static compressBlock(input: Uint8Array, start: number, end: number, output: number[]) {
            var HASH_BITS = 14;
            var table = new Int32Array(1 << HASH_BITS);  // block-relative position + 1, 0 is empty
            var literal = start;
            var i = start;
            while (i + 4 <= end) {
                var word = Snappy.load32(input, i);
                var h = Snappy.mul32(word, 0x1e35a7bd) >>> (32 - HASH_BITS);
                var candidate = table[h] - 1 + start;
                table[h] = i - start + 1;
                if (candidate < start || Snappy.load32(input, candidate) !== word) {
                    i++;
                    continue;
                }
                var len = 4;
                while (i + len < end && input[candidate + len] === input[i + len])
                    len++;
                Snappy.emitLiteral(input, literal, i, output);
                Snappy.emitCopy(i - candidate, len, output);
                i += len;
                literal = i;
            }
            Snappy.emitLiteral(input, literal, end, output);
        }

        private static emitLiteral(input: Uint8Array, from: number, to: number, output: number[]) {
            var n = to - from;
            if (n === 0)
                return;
            if (n <= 60) {
                output.push((n - 1) << 2);
            } else {
                var bytes: number[] = [];
                for (var v = n - 1; v > 0; v = Math.floor(v / 256))
                    bytes.push(v & 255);
                output.push((59 + bytes.length) << 2);
                for (var k = 0; k < bytes.length; k++)
                    output.push(bytes[k]);
            }
            for (var i = from; i < to; i++)
                output.push(input[i]);
        }

        private static emitCopy(offset: number, len: number, output: number[]) {
            // leave at least 4 bytes for the last element, which a 1 byte offset copy needs
            while (len >= 68) {
                Snappy.emitCopy2(offset, 64, output);
                len -= 64;
            }
            if (len > 64) {
                Snappy.emitCopy2(offset, 60, output);
                len -= 60;
            }
            if (len < 12 && offset < 2048)
                output.push(1 | ((len - 4) << 2) | ((offset >>> 8) << 5), offset & 255);
            else
                Snappy.emitCopy2(offset, len, output);
        }

        private static emitCopy2(offset: number, len: number, output: number[]) {
            output.push(2 | ((len - 1) << 2), offset & 255, offset >>> 8);
        }

        private static load32(input: Uint8Array, i: number): number {
            return (input[i] | (input[i + 1] << 8) | (input[i + 2] << 16) | (input[i + 3] << 24)) >>> 0;
        }

        /** 32-bit multiplication without Math.imul, which ES5 lacks */
        private static mul32(a: number, b: number): number {
            var lo = (a & 0xffff) * b;
            var hi = ((a >>> 16) * b) & 0xffff;
            return (lo + hi * 65536) >>> 0;
        }

        static pushVarint(output: number[], value: number) {
            while (value >= 128) {
                output.push((value % 128) + 128);
                value = Math.floor(value / 128);
            }
            output.push(value);
        }
    }
}
