"use strict";

namespace Sereal {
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
            var packet = new WriteBuffer();
            packet.writeByte(0x3d);
            packet.writeByte(this.protocolVersion < 3 ? 0x73 : 0xf3);
            packet.writeByte(0x72);
            packet.writeByte(0x6c);
            packet.writeByte(versionAndType);
            if (arguments.length > 1) {
                if (this.protocolVersion < 2)
                    throw new SerealException("header metadata requires protocol version 2 or later");
                var header = new WriteBuffer();
                new BodyWriter(this.protocolVersion, 1, header).write(metadata, 0);
                packet.writeVarint(header.length + 1);
                packet.writeByte(1);
                packet.writeBytes(header.bytes());
            } else {
                packet.writeByte(0);
            }
            var headerLength = packet.length;
            var firstOffset = this.protocolVersion === 1 ? headerLength : 1;
            if (type === 0 && this.checksumKey == null) {
                new BodyWriter(this.protocolVersion, firstOffset, packet).write(value, 0);
                return packet.finish();
            }

            var body = new WriteBuffer();
            new BodyWriter(this.protocolVersion, firstOffset, body).write(value, 0);
            var bytes: Uint8Array = body.bytes();
            var framing = new WriteBuffer(16);
            if (type === 3) {
                var inflatedLength = bytes.length;
                bytes = Compression.deflate(bytes);
                framing.writeVarint(inflatedLength);
                framing.writeVarint(bytes.length);
            } else if (type === 2 || type === 4) {
                bytes = type === 2 ? Snappy.compress(bytes) : Compression.zstdCompress(bytes);
                framing.writeVarint(bytes.length);
            }
            if (this.checksumKey != null) {
                packet.writeByte(this.checksumType);
                packet.writeByte(Checksum.tagLength(this.checksumType));
                var size = new WriteBuffer(16);
                size.writeVarint(framing.length + bytes.length);
                var sizeBytes = size.bytes();
                var tag = Checksum.digest(this.checksumKey, this.checksumType, packet.bytes(),
                                          sizeBytes, framing.bytes(), bytes);
                packet.writeBytes(tag);
                packet.writeBytes(sizeBytes);
            }
            var result = new Uint8Array(packet.length + framing.length + bytes.length);
            result.set(packet.bytes());
            result.set(framing.bytes(), packet.length);
            result.set(bytes, packet.length + framing.length);
            return result;
        }
    }

    const textEncoder = typeof TextEncoder === "function" ? new TextEncoder() : null;
    const nonAscii = /[^\x00-\x7f]/;
    const minimumInt64 = -(1n << 63n);
    const uint64Limit = 1n << 64n;

    function utf8Length(value: string): number {
        if (!nonAscii.test(value))
            return value.length;
        var length = value.length;
        for (var i = 0; i < value.length; i++) {
            var code = value.charCodeAt(i);
            if (code < 0x80)
                continue;
            if (code < 0x800) {
                length++;
            } else if (code < 0xd800 || code > 0xdfff) {
                length += 2;
            } else {
                // TextEncoder replaces lone surrogates. Preserve the encoder's URIError instead.
                var low = value.charCodeAt(i + 1);
                if (code >= 0xdc00 || !(low >= 0xdc00 && low <= 0xdfff))
                    throw new URIError("URI malformed");
                i++;
                length += 2;
            }
        }
        return length;
    }

    function varintLength(value: number): number {
        var length = 1;
        while (value >= 128) {
            value = Math.floor(value / 128);
            length++;
        }
        return length;
    }

    class WriteBuffer {
        length = 0;
        private storage: Uint8Array<ArrayBuffer>;
        private doubles: DataView;

        constructor(capacity = 128) {
            this.storage = new Uint8Array(capacity);
        }

        private reserve(count: number) {
            var required = this.length + count;
            if (required <= this.storage.length)
                return;
            var next = new Uint8Array(Math.max(required, this.storage.length * 2));
            next.set(this.storage.subarray(0, this.length));
            this.storage = next;
            this.doubles = null;
        }

        writeByte(value: number) {
            this.reserve(1);
            this.storage[this.length++] = value;
        }

        writeVarint(value: number) {
            this.reserve(8);
            var position = this.length;
            while (value >= 128) {
                this.storage[position++] = (value & 127) | 128;
                value = Math.floor(value / 128);
            }
            this.storage[position++] = value;
            this.length = position;
        }

        writeBigVarint(value: bigint) {
            this.reserve(10);
            var position = this.length;
            while (value >= 128n) {
                this.storage[position++] = Number(value & 127n) | 128;
                value >>= 7n;
            }
            this.storage[position++] = Number(value);
            this.length = position;
        }

        writeDouble(value: number) {
            this.reserve(8);
            if (this.doubles == null)
                this.doubles = new DataView(this.storage.buffer);
            this.doubles.setFloat64(this.length, value, true);
            this.length += 8;
        }

        writeBytes(bytes: ArrayLike<number>) {
            this.reserve(bytes.length);
            this.storage.set(bytes, this.length);
            this.length += bytes.length;
        }

        writeUTF8(value: string, length: number) {
            this.reserve(length);
            textEncoder.encodeInto(value, this.storage.subarray(this.length, this.length + length));
            this.length += length;
        }

        trackTag(position: number) {
            this.storage[position] |= Consts.TRACK_FLAG;
        }

        bytes(): Uint8Array {
            return this.storage.subarray(0, this.length);
        }

        finish(): Uint8Array {
            return this.length === this.storage.length ? this.storage : this.storage.slice(0, this.length);
        }
    }

    class BodyWriter {
        private tracked = new WeakMap();
        private keyOffsets: Map<string, number>;
        private offsetAdjustment: number;

        constructor(private version: number, firstOffset: number, private data: WriteBuffer) {
            // Offsets are relative to the body even when the buffer already holds the header.
            this.offsetAdjustment = firstOffset - data.length;
        }

        write(value: any, depth: number) {
            if (depth >= 300)
                throw new SerealException("nesting exceeds the encoder limit");
            if (value == null) {
                this.data.writeByte(Tags.UNDEF);
            } else if (typeof value === "boolean") {
                this.data.writeByte(this.version >= 5 ? (value ? Tags.YES : Tags.NO) : (value ? Tags.TRUE : Tags.FALSE));
            } else if (typeof value === "number") {
                if (Math.floor(value) === value && Math.abs(value) <= Consts.MAX_SAFE_INTEGER && 1 / value !== -Infinity)
                    this.writeInteger(value);
                else {
                    this.data.writeByte(Tags.DOUBLE);
                    this.data.writeDouble(value);
                }
            } else if (typeof value === "bigint") {
                if (value < minimumInt64 || value >= uint64Limit)
                    throw new SerealException("integer outside the Sereal 64-bit range");
                this.writeInteger(value);
            } else if (typeof value === "string") {
                this.writeString(value);
            } else if (value instanceof Alias) {
                this.write(value.obj, depth + 1);
            } else if (value instanceof Float128) {
                if (this.version < 5 || value.wireBytes.length !== 16)
                    throw new SerealException("FLOAT_128 requires 16 bytes and protocol version 5 or later");
                this.data.writeByte(Tags.FLOAT_128);
                this.data.writeBytes(value.wireBytes);
            } else if (value instanceof VString) {
                if (this.version < 6)
                    throw new SerealException("v-strings require protocol version 6 or later");
                var vstring = VString.parse(value.spelling);
                this.data.writeByte(Tags.EXTEND);
                this.data.writeByte(nonAscii.test(vstring.value) ? 39 : 38);
                this.data.writeVarint(vstring.spelling.length);
                this.data.writeBytes(Utils.stringToBytes(vstring.spelling));
            } else {
                var kind = Object.prototype.toString.call(value);
                if (kind === "[object Uint8Array]") {
                    if (value.length < 32)
                        this.data.writeByte(96 + value.length);
                    else {
                        this.data.writeByte(Tags.BINARY);
                        this.data.writeVarint(value.length);
                    }
                    this.data.writeBytes(value);
                } else {
                    var array = Array.isArray(value);
                    if (!array && (kind !== "[object Object]" || !this.hasPlainPrototype(value)))
                        throw new SerealException("unsupported JavaScript value");
                    this.writeAggregate(value, depth, array);
                }
            }
        }

        private hasPlainPrototype(value: object): boolean {
            var prototype = Object.getPrototypeOf(value);
            return prototype === null || prototype === Object.prototype || Object.getPrototypeOf(prototype) === null;
        }

        private writeInteger(value: any) {
            if (value >= -16 && value <= 15) {
                this.data.writeByte(Number(value) & 31);
                return;
            }
            if (value >= 0) {
                this.data.writeByte(Tags.VARINT);
            } else if (this.version >= 6) {
                this.data.writeByte(Tags.NEG_VARINT);
                value = -value;
            } else {
                this.data.writeByte(Tags.ZIGZAG);
                if (typeof value === "number" && value >= -4503599627370496)
                    value = -2 * value - 1;
                else {
                    if (typeof BigInt !== "function")
                        throw new SerealException("large negative integers in protocol v1–v5 require BigInt");
                    value = -BigInt(value) * 2n - 1n;
                }
            }
            if (typeof value === "number")
                this.data.writeVarint(value);
            else
                this.data.writeBigVarint(value);
        }

        private writeString(value: string) {
            if (textEncoder && typeof textEncoder.encodeInto === "function") {
                var length = utf8Length(value);
                this.data.writeByte(Tags.STR_UTF8);
                this.data.writeVarint(length);
                this.data.writeUTF8(value, length);
                return;
            }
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
            this.data.writeByte(Tags.STR_UTF8);
            this.data.writeVarint(bytes.length);
            this.data.writeBytes(bytes);
        }

        private writeKey(key: string) {
            var previous = this.keyOffsets.get(key);
            if (previous !== undefined) {
                this.data.writeByte(Tags.COPY);
                this.data.writeVarint(previous);
                return;
            }
            var start = this.data.length;
            this.writeString(key);
            var offset = this.offsetAdjustment + start;
            if (1 + varintLength(offset) < this.data.length - start)
                this.keyOffsets.set(key, offset);
        }

        private writeAggregate(value: any, depth: number, array: boolean) {
            var previous = this.tracked.get(value);
            if (previous !== undefined) {
                this.data.trackTag(previous);
                this.data.writeByte(Tags.REFP);
                this.data.writeVarint(this.offsetAdjustment + previous);
                return;
            }
            this.data.writeByte(Tags.REFN);
            this.tracked.set(value, this.data.length);
            if (array) {
                this.data.writeByte(Tags.ARRAY);
                this.data.writeVarint(value.length);
                for (var i = 0; i < value.length; i++)
                    this.write(value[i], depth + 1);
            } else {
                var keys = Object.keys(value);
                if (this.keyOffsets == null)
                    this.keyOffsets = new Map();
                this.data.writeByte(Tags.HASH);
                this.data.writeVarint(keys.length);
                for (var i = 0; i < keys.length; i++) {
                    this.writeKey(keys[i]);
                    this.write(value[keys[i]], depth + 1);
                }
            }
        }
    }
}
