"use strict";

declare var WeakMap: any;

module Sereal {
    export interface EncoderOptions {
        checksumKey?: Uint8Array;
        checksumPolicy?: string;
        checksumType?: number;
    }

    export class Encoder {
        private checksumKey: Uint8Array;
        private checksumType: number;

        constructor(private protocolVersion = 7, private compression = "raw", options: EncoderOptions = {}) {
            if (Math.floor(protocolVersion) !== protocolVersion || protocolVersion < 1 || protocolVersion > 7)
                throw new SerealException("protocolVersion must be an integer from 1 to 7");
            if (compression !== "raw" && compression !== "snappy" &&
                !(compression === "zlib" && protocolVersion >= 3) && !(compression === "zstd" && protocolVersion >= 4))
                throw new SerealException("unsupported compression for protocol version " + protocolVersion);
            this.checksumType = options.checksumType == null ? 2 : options.checksumType;
            if (!Checksum.tagLength(this.checksumType))
                throw new SerealException("checksumType must be 0, 1 or 2");
            if (options.checksumKey != null) {
                if (protocolVersion < 6)
                    throw new SerealException("keyed checksums require protocol version 6 or later");
                Checksum.checkKey(options.checksumKey);
                this.checksumKey = new Uint8Array(options.checksumKey);
            }
            var minChecksumMode = Checksum.requiredMode(Checksum.parsePolicy(options.checksumPolicy));
            if (minChecksumMode && this.checksumKey == null)
                throw new SerealException("checksumPolicy requires a checksumKey");
            if (this.checksumType + 1 < minChecksumMode)
                throw new SerealException("checksumPolicy requires checksum mode v" + minChecksumMode + " or higher");
        }

        encode(value: any, metadata?: any): Uint8Array {
            var type = { raw: 0, snappy: 2, zlib: 3, zstd: 4 }[this.compression];
            var versionAndType = this.protocolVersion | (type << 4);
            if (this.checksumKey != null)
                versionAndType |= 0x80;
            var packet = [0x3d, this.protocolVersion < 3 ? 0x73 : 0xf3, 0x72, 0x6c,
                          versionAndType];
            if (arguments.length > 1) {
                if (this.protocolVersion < 2)
                    throw new SerealException("header metadata requires protocol version 2 or later");
                var header = new BodyWriter(this.protocolVersion, 1);
                header.write(metadata, 0);
                writeVarint(packet, header.data.length + 1);
                packet.push(1);
                packet = packet.concat(header.data);
            } else {
                packet.push(0);
            }
            var headerLength = packet.length;
            var body = new BodyWriter(this.protocolVersion, this.protocolVersion === 1 ? headerLength : 1);
            body.write(value, 0);
            var bytes = new Uint8Array(body.data);
            if (type === 3) {
                var inflatedLength = bytes.length;
                bytes = Compression.deflate(bytes);
                writeVarint(packet, inflatedLength);
                writeVarint(packet, bytes.length);
            } else if (type === 2 || type === 4) {
                bytes = type === 2 ? Snappy.compress(bytes) : Compression.zstdCompress(bytes);
                writeVarint(packet, bytes.length);
            }
            if (this.checksumKey != null) {
                var framing = packet.splice(headerLength);
                packet.push(this.checksumType, Checksum.tagLength(this.checksumType));
                var size = [];
                writeVarint(size, framing.length + bytes.length);
                var tag = Checksum.digest(this.checksumKey, this.checksumType, new Uint8Array(packet),
                                          new Uint8Array(size), new Uint8Array(framing), bytes);
                packet = packet.concat(Array.prototype.slice.call(tag), size, framing);
            }
            var result = new Uint8Array(packet.length + bytes.length);
            result.set(packet);
            result.set(bytes, packet.length);
            return result;
        }
    }

    function writeVarint(output: number[], value: number) {
        while (value >= 128) {
            output.push((value % 128) + 128);
            value = Math.floor(value / 128);
        }
        output.push(value);
    }

    class BodyWriter {
        data: number[] = [];
        private tracked = new WeakMap();

        constructor(private version: number, private firstOffset: number) { }

        write(value: any, depth: number) {
            if (depth >= 300)
                throw new SerealException("nesting exceeds the encoder limit");
            if (value == null) {
                this.data.push(Tags.UNDEF);
            } else if (typeof value === "boolean") {
                this.data.push(this.version >= 5 ? (value ? Tags.YES : Tags.NO) : (value ? Tags.TRUE : Tags.FALSE));
            } else if (typeof value === "number") {
                if (Math.floor(value) === value && Math.abs(value) <= Consts.MAX_SAFE_INTEGER && 1 / value !== -Infinity)
                    this.writeInteger(value);
                else {
                    var bits = new DataView(new ArrayBuffer(8));
                    bits.setFloat64(0, value, true);
                    this.data.push(Tags.DOUBLE);
                    this.writeBytes(new Uint8Array(bits.buffer));
                }
            } else if (typeof value === "bigint") {
                var bound = BigInt(1) << BigInt(63);
                if (value < -bound || value >= (bound << BigInt(1)))
                    throw new SerealException("integer outside the Sereal 64-bit range");
                this.writeInteger(value);
            } else if (typeof value === "string") {
                this.writeString(value);
            } else if (value instanceof Alias) {
                this.write(value.obj, depth + 1);
            } else if (value instanceof Float128) {
                if (this.version < 5 || value.wireBytes.length !== 16)
                    throw new SerealException("FLOAT_128 requires 16 bytes and protocol version 5 or later");
                this.data.push(Tags.FLOAT_128);
                this.writeBytes(value.wireBytes);
            } else if (value instanceof VString) {
                if (this.version < 6)
                    throw new SerealException("v-strings require protocol version 6 or later");
                var vstring = VString.parse(value.spelling);
                this.data.push(Tags.EXTEND, /[^\x00-\x7f]/.test(vstring.value) ? 39 : 38);
                writeVarint(this.data, vstring.spelling.length);
                this.writeBytes(Utils.stringToBytes(vstring.spelling));
            } else if (Object.prototype.toString.call(value) === "[object Uint8Array]") {
                if (value.length < 32)
                    this.data.push(96 + value.length);
                else {
                    this.data.push(Tags.BINARY);
                    writeVarint(this.data, value.length);
                }
                this.writeBytes(value);
            } else if (Array.isArray(value) || this.isPlainObject(value)) {
                this.writeAggregate(value, depth);
            } else {
                throw new SerealException("unsupported JavaScript value");
            }
        }

        private isPlainObject(value: any): boolean {
            if (Object.prototype.toString.call(value) !== "[object Object]")
                return false;
            var prototype = Object.getPrototypeOf(value);
            return prototype === null || Object.getPrototypeOf(prototype) === null;
        }

        private writeInteger(value: any) {
            if (value >= -16 && value <= 15) {
                this.data.push(Number(value) & 31);
                return;
            }
            if (value >= 0) {
                this.data.push(Tags.VARINT);
            } else if (this.version >= 6) {
                this.data.push(Tags.NEG_VARINT);
                value = -value;
            } else {
                this.data.push(Tags.ZIGZAG);
                if (typeof value === "number" && value >= -4503599627370496)
                    value = -2 * value - 1;
                else {
                    if (typeof BigInt !== "function")
                        throw new SerealException("large negative integers in protocol v1–v5 require BigInt");
                    value = -BigInt(value) * BigInt(2) - BigInt(1);
                }
            }
            if (typeof value === "number") {
                writeVarint(this.data, value);
            } else {
                while (value >= BigInt(128)) {
                    this.data.push(Number(value & BigInt(127)) + 128);
                    value >>= BigInt(7);
                }
                this.data.push(Number(value));
            }
        }

        private writeString(value: string) {
            var utf8 = encodeURIComponent(value);
            var bytes = [];
            for (var i = 0; i < utf8.length; i++) {
                if (utf8.charAt(i) === "%") {
                    bytes.push(parseInt(utf8.substr(i + 1, 2), 16));
                    i += 2;
                } else {
                    bytes.push(utf8.charCodeAt(i));
                }
            }
            this.data.push(Tags.STR_UTF8);
            writeVarint(this.data, bytes.length);
            this.writeBytes(bytes);
        }

        private writeBytes(bytes: ArrayLike<number>) {
            for (var i = 0; i < bytes.length; i++)
                this.data.push(bytes[i]);
        }

        private writeAggregate(value: any, depth: number) {
            var previous = this.tracked.get(value);
            if (previous !== undefined) {
                this.data[previous] |= Consts.TRACK_FLAG;
                this.data.push(Tags.REFP);
                writeVarint(this.data, this.firstOffset + previous);
                return;
            }
            this.data.push(Tags.REFN);
            this.tracked.set(value, this.data.length);
            if (Array.isArray(value)) {
                this.data.push(Tags.ARRAY);
                writeVarint(this.data, value.length);
                for (var i = 0; i < value.length; i++)
                    this.write(value[i], depth + 1);
            } else {
                var keys = Object.keys(value);
                this.data.push(Tags.HASH);
                writeVarint(this.data, keys.length);
                for (var i = 0; i < keys.length; i++) {
                    this.writeString(keys[i]);
                    this.write(value[keys[i]], depth + 1);
                }
            }
        }
    }
}
