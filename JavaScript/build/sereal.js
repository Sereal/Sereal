"use strict";
var Sereal;
(function (Sereal) {
    var Checksum;
    (function (Checksum) {
        let Policy;
        (function (Policy) {
            Policy[Policy["Die"] = 0] = "Die";
            Policy[Policy["VerifyIfAvailable"] = 1] = "VerifyIfAvailable";
            Policy[Policy["Ignore"] = 2] = "Ignore";
            Policy[Policy["IgnoreWarn"] = 3] = "IgnoreWarn";
            Policy[Policy["RequireV1"] = 4] = "RequireV1";
            Policy[Policy["RequireV2"] = 5] = "RequireV2";
            Policy[Policy["RequireV3"] = 6] = "RequireV3";
        })(Policy = Checksum.Policy || (Checksum.Policy = {}));
        function parsePolicy(name) {
            if (name == null)
                return Policy.Die;
            if (typeof name === "string") {
                switch (name.replace(/-/g, "_")) {
                    case "die":
                    case "allow_unsigned": return Policy.Die;
                    case "verify_if_available": return Policy.VerifyIfAvailable;
                    case "ignore": return Policy.Ignore;
                    case "ignore_warn": return Policy.IgnoreWarn;
                    case "require":
                    case "require_key":
                    case "require_v1": return Policy.RequireV1;
                    case "require_v2": return Policy.RequireV2;
                    case "require_v3": return Policy.RequireV3;
                }
            }
            throw new Sereal.SerealException("invalid checksumPolicy");
        }
        Checksum.parsePolicy = parsePolicy;
        function requiredMode(policy) {
            return policy >= Policy.RequireV1 ? policy - Policy.RequireV1 + 1 : 0;
        }
        Checksum.requiredMode = requiredMode;
        function tagLength(type) {
            return type === 0 ? 8 : type === 1 || type === 2 ? 16 : 0;
        }
        Checksum.tagLength = tagLength;
        function checkKey(key) {
            if (Object.prototype.toString.call(key) !== "[object Uint8Array]" || key.length !== 16)
                throw new Sereal.SerealException("checksumKey must be exactly 16 bytes");
        }
        Checksum.checkKey = checkKey;
        function digest(key, type, ...parts) {
            checkKey(key);
            if (!tagLength(type))
                throw new Sereal.SerealException("unsupported checksum type " + type);
            var hash = new SipHash(key, type);
            for (var i = 0; i < parts.length; i++)
                hash.update(parts[i]);
            return hash.finish();
        }
        Checksum.digest = digest;
        function prepareKey(secret = new Uint8Array(0), salt = new Uint8Array(0)) {
            var key = digest(Sereal.Utils.stringToBytes("Call me Ishmael."), 1, Sereal.Utils.stringToBytes("Out damned spot!"), salt);
            return digest(key, 1, Sereal.Utils.stringToBytes("Luke, I am your father."), secret);
        }
        Checksum.prepareKey = prepareKey;
        class SipHash {
            constructor(key, type) {
                this.type = type;
                this.tail = new Uint8Array(8);
                this.tailView = new DataView(this.tail.buffer);
                this.tailLength = 0;
                this.lengthByte = 0;
                this.state = new Uint32Array([
                    0x70736575, 0x736f6d65, 0x6e646f6d, 0x646f7261,
                    0x6e657261, 0x6c796765, 0x79746573, 0x74656462
                ]);
                var words = new DataView(key.buffer, key.byteOffset, key.byteLength);
                for (var i = 0; i < 8; i++)
                    this.state[i] ^= words.getUint32((i % 4) * 4, true);
                if (type !== 0)
                    this.state[2] ^= 0xee;
                this.compressionRounds = type === 2 ? 3 : 2;
                this.finalRounds = type === 2 ? 6 : 4;
            }
            update(bytes) {
                this.lengthByte = (this.lengthByte + bytes.length) & 255;
                var pos = 0;
                if (this.tailLength) {
                    while (pos < bytes.length && this.tailLength < 8)
                        this.tail[this.tailLength++] = bytes[pos++];
                    if (this.tailLength < 8)
                        return;
                    this.compress(this.tailView.getUint32(0, true), this.tailView.getUint32(4, true));
                    this.tailLength = 0;
                }
                var words = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
                for (; pos + 8 <= bytes.length; pos += 8)
                    this.compress(words.getUint32(pos, true), words.getUint32(pos + 4, true));
                while (pos < bytes.length)
                    this.tail[this.tailLength++] = bytes[pos++];
            }
            finish() {
                for (var i = this.tailLength; i < 7; i++)
                    this.tail[i] = 0;
                this.tail[7] = this.lengthByte;
                this.compress(this.tailView.getUint32(0, true), this.tailView.getUint32(4, true));
                this.state[4] ^= this.type === 0 ? 0xff : 0xee;
                this.rounds(this.finalRounds);
                var output = new Uint8Array(tagLength(this.type));
                var view = new DataView(output.buffer);
                this.writeTag(view, 0);
                if (this.type !== 0) {
                    this.state[2] ^= 0xdd;
                    this.rounds(this.finalRounds);
                    this.writeTag(view, 8);
                }
                return output;
            }
            writeTag(view, offset) {
                var s = this.state;
                view.setUint32(offset, s[0] ^ s[2] ^ s[4] ^ s[6], true);
                view.setUint32(offset + 4, s[1] ^ s[3] ^ s[5] ^ s[7], true);
            }
            compress(low, high) {
                this.state[6] ^= low;
                this.state[7] ^= high;
                this.rounds(this.compressionRounds);
                this.state[0] ^= low;
                this.state[1] ^= high;
            }
            rounds(count) {
                for (var i = 0; i < count; i++) {
                    this.mix(0, 2, 13);
                    this.swap(0);
                    this.mix(4, 6, 16);
                    this.mix(0, 6, 21);
                    this.mix(4, 2, 17);
                    this.swap(4);
                }
            }
            mix(left, right, shift) {
                var s = this.state;
                var sum = s[left] + s[right];
                s[left] = sum;
                s[left + 1] += s[right + 1] + (sum >= 0x100000000 ? 1 : 0);
                var low = s[right];
                var high = s[right + 1];
                s[right] = ((low << shift) | (high >>> (32 - shift))) ^ s[left];
                s[right + 1] = ((high << shift) | (low >>> (32 - shift))) ^ s[left + 1];
            }
            swap(index) {
                var low = this.state[index];
                this.state[index] = this.state[index + 1];
                this.state[index + 1] = low;
            }
        }
    })(Checksum = Sereal.Checksum || (Sereal.Checksum = {}));
})(Sereal || (Sereal = {}));
var Sereal;
(function (Sereal) {
    class SerealDocument {
    }
    Sereal.SerealDocument = SerealDocument;
    class SerealDocumentHeader {
    }
    Sereal.SerealDocumentHeader = SerealDocumentHeader;
    class PerlReference {
        constructor(_value) {
            this._value = _value;
        }
        getValue() {
            return this._value;
        }
    }
    Sereal.PerlReference = PerlReference;
    class PerlObject {
        constructor(name, obj) {
            this.name = name;
            this.obj = obj;
        }
    }
    Sereal.PerlObject = PerlObject;
    class Float128 {
        constructor(wireBytes) {
            this.wireBytes = wireBytes;
        }
    }
    Sereal.Float128 = Float128;
    class VString {
        constructor(spelling, value) {
            this.spelling = spelling;
            this.value = value;
        }
        static parse(spelling) {
            if (!spelling || !/^v?[0-9_]*(\.[0-9][0-9_]*)*$/.test(spelling) || /[\r\n]/.test(spelling))
                throw new SerealException("invalid v-string spelling");
            var components = spelling.replace(/^v/, "").split(".");
            var value = "";
            for (var i = 0; i < components.length; i++) {
                var digits = components[i].replace(/_/g, "") || "0";
                var point = Number(digits);
                if (point > Consts.MAX_SAFE_INTEGER && typeof BigInt === "function") {
                    var mask = (BigInt(1) << BigInt(64)) - BigInt(1);
                    point = Number(BigInt(digits) & mask);
                }
                if (point > 0x10ffff)
                    throw new SerealException("v-string component cannot be represented in JavaScript");
                if (point <= 0xffff)
                    value += String.fromCharCode(point);
                else {
                    point -= 0x10000;
                    value += String.fromCharCode(0xd800 + (point >> 10), 0xdc00 + (point & 1023));
                }
            }
            return new VString(spelling, value);
        }
    }
    Sereal.VString = VString;
    class Alias {
        constructor(obj) {
            this.obj = obj;
        }
    }
    Sereal.Alias = Alias;
    class SerealException extends Error {
        constructor(msg) {
            super(msg);
            this.msg = msg;
        }
    }
    Sereal.SerealException = SerealException;
    class WeakReference {
        constructor(obj) {
            this.obj = obj;
        }
    }
    Sereal.WeakReference = WeakReference;
    class Padded {
        constructor(value) {
            this.value = value;
        }
    }
    Sereal.Padded = Padded;
    class varint {
        static read(buf, offset, out) {
            var res = 0, offset = offset || 0, shift = 0, counter = offset, b, l = buf.length;
            do {
                if (counter >= l) {
                    if (out != null)
                        out.bytesRead = 0;
                    return undefined;
                }
                b = buf[counter++];
                res += shift < 28
                    ? (b & varint.REST) << shift
                    : (b & varint.REST) * Math.pow(2, shift);
                shift += 7;
            } while (b >= varint.MSB);
            if (out != null)
                out.bytesRead = counter - offset;
            return res;
        }
    }
    varint.MSB = 0x80;
    varint.REST = 0x7F;
    Sereal.varint = varint;
    class Utils {
        static bytesToString(arr) {
            var value = "";
            for (var start = 0; start < arr.length; start += 8192)
                value += String.fromCharCode.apply(null, arr.subarray(start, start + 8192));
            return value;
        }
        static stringToBytes(str) {
            var arr = new Uint8Array(str.length);
            for (var i = 0, strLen = str.length; i < strLen; i++) {
                arr[i] = str.charCodeAt(i);
            }
            return arr;
        }
    }
    Sereal.Utils = Utils;
    let Consts;
    (function (Consts) {
        /** (0x6c) + (0x72 << 8) + (0x73 << 16) + (0x3d << 24) == 0x6c72733d */
        Consts[Consts["MAGIC"] = 1039364716] = "MAGIC";
        /** (0x6c) + (0x72 << 8) + (0x73 << 16) + (0x3d << 24) == 0x6c72733d */
        Consts[Consts["MAGIC_OLD"] = 1030976108] = "MAGIC_OLD";
        Consts[Consts["MAX_SAFE_INTEGER"] = 9007199254740991] = "MAX_SAFE_INTEGER";
        /** lower 5 bits */
        Consts[Consts["MASK_SHORT_BINARY_LEN"] = 31] = "MASK_SHORT_BINARY_LEN";
        /** 0 0x00 0b00000000 small positive integer - value in low 4 bits (identity) */
        Consts[Consts["POS_LOW"] = 0] = "POS_LOW";
        /** 15 0x0f 0b00001111 small positive integer - value in low 4 bits (identity) */
        Consts[Consts["POS_HIGH"] = 15] = "POS_HIGH";
        /** 16 0x10 0b00010000 small negative integer - value in low 4 bits (k+32) */
        Consts[Consts["NEG_LOW"] = 16] = "NEG_LOW";
        /** 31 0x1f 0b00011111 small negative integer - value in low 4 bits (k+32) */
        Consts[Consts["NEG_HIGH"] = 31] = "NEG_HIGH";
        /** 64 0x40 0b01000000 [<ITEM-TAG> ...] - count of items in low 4 bits (ARRAY must be refcnt=1) */
        Consts[Consts["ARRAYREF_LOW"] = 64] = "ARRAYREF_LOW";
        /** 79 0x4f 0b01001111 [<ITEM-TAG> ...] - count of items in low 4 bits (ARRAY must be refcnt=1) */
        Consts[Consts["ARRAYREF_HIGH"] = 79] = "ARRAYREF_HIGH";
        /** 80 0x50 0b01010000 [<KEY-TAG> <ITEM-TAG> ...] - count in low 4 bits, key/value pairs (HASH must be refcnt=1) */
        Consts[Consts["HASHREF_LOW"] = 80] = "HASHREF_LOW";
        /** 95 0x5f 0b01011111 [<KEY-TAG> <ITEM-TAG> ...] - count in low 4 bits, key/value pairs (HASH must be refcnt=1) */
        Consts[Consts["HASHREF_HIGH"] = 95] = "HASHREF_HIGH";
        /** 96 0x60 0b01100000 <BYTES> - binary/latin1 string, length encoded in low 5 bits of tag */
        Consts[Consts["SHORT_BINARY_LOW"] = 96] = "SHORT_BINARY_LOW";
        /** 127 0x7f 0b01111111 <BYTES> - binary/latin1 string, length encoded in low 5 bits of tag */
        Consts[Consts["SHORT_BINARY_HIGH"] = 127] = "SHORT_BINARY_HIGH";
        /** 128 0x80 0b10000000 if this bit is set track the item */
        Consts[Consts["TRACK_FLAG"] = 128] = "TRACK_FLAG";
    })(Consts = Sereal.Consts || (Sereal.Consts = {}));
    let Tags;
    (function (Tags) {
        Tags[Tags["POS_0"] = 0] = "POS_0";
        Tags[Tags["POS_1"] = 1] = "POS_1";
        Tags[Tags["POS_2"] = 2] = "POS_2";
        Tags[Tags["POS_3"] = 3] = "POS_3";
        Tags[Tags["POS_4"] = 4] = "POS_4";
        Tags[Tags["POS_5"] = 5] = "POS_5";
        Tags[Tags["POS_6"] = 6] = "POS_6";
        Tags[Tags["POS_7"] = 7] = "POS_7";
        Tags[Tags["POS_8"] = 8] = "POS_8";
        Tags[Tags["POS_9"] = 9] = "POS_9";
        Tags[Tags["POS_10"] = 10] = "POS_10";
        Tags[Tags["POS_11"] = 11] = "POS_11";
        Tags[Tags["POS_12"] = 12] = "POS_12";
        Tags[Tags["POS_13"] = 13] = "POS_13";
        Tags[Tags["POS_14"] = 14] = "POS_14";
        Tags[Tags["POS_15"] = 15] = "POS_15";
        Tags[Tags["NEG_16"] = 16] = "NEG_16";
        Tags[Tags["NEG_15"] = 17] = "NEG_15";
        Tags[Tags["NEG_14"] = 18] = "NEG_14";
        Tags[Tags["NEG_13"] = 19] = "NEG_13";
        Tags[Tags["NEG_12"] = 20] = "NEG_12";
        Tags[Tags["NEG_11"] = 21] = "NEG_11";
        Tags[Tags["NEG_10"] = 22] = "NEG_10";
        Tags[Tags["NEG_9"] = 23] = "NEG_9";
        Tags[Tags["NEG_8"] = 24] = "NEG_8";
        Tags[Tags["NEG_7"] = 25] = "NEG_7";
        Tags[Tags["NEG_6"] = 26] = "NEG_6";
        Tags[Tags["NEG_5"] = 27] = "NEG_5";
        Tags[Tags["NEG_4"] = 28] = "NEG_4";
        Tags[Tags["NEG_3"] = 29] = "NEG_3";
        Tags[Tags["NEG_2"] = 30] = "NEG_2";
        Tags[Tags["NEG_1"] = 31] = "NEG_1";
        Tags[Tags["VARINT"] = 32] = "VARINT";
        Tags[Tags["ZIGZAG"] = 33] = "ZIGZAG";
        Tags[Tags["FLOAT"] = 34] = "FLOAT";
        Tags[Tags["DOUBLE"] = 35] = "DOUBLE";
        Tags[Tags["LONG_DOUBLE"] = 36] = "LONG_DOUBLE";
        Tags[Tags["UNDEF"] = 37] = "UNDEF";
        Tags[Tags["BINARY"] = 38] = "BINARY";
        Tags[Tags["STR_UTF8"] = 39] = "STR_UTF8";
        Tags[Tags["REFN"] = 40] = "REFN";
        Tags[Tags["REFP"] = 41] = "REFP";
        Tags[Tags["HASH"] = 42] = "HASH";
        Tags[Tags["ARRAY"] = 43] = "ARRAY";
        Tags[Tags["OBJECT"] = 44] = "OBJECT";
        Tags[Tags["OBJECTV"] = 45] = "OBJECTV";
        Tags[Tags["ALIAS"] = 46] = "ALIAS";
        Tags[Tags["COPY"] = 47] = "COPY";
        Tags[Tags["WEAKEN"] = 48] = "WEAKEN";
        Tags[Tags["REGEXP"] = 49] = "REGEXP";
        Tags[Tags["OBJECT_FREEZE"] = 50] = "OBJECT_FREEZE";
        Tags[Tags["OBJECTV_FREEZE"] = 51] = "OBJECTV_FREEZE";
        Tags[Tags["RESERVED_0"] = 52] = "RESERVED_0";
        Tags[Tags["NO"] = 52] = "NO";
        Tags[Tags["RESERVED_1"] = 53] = "RESERVED_1";
        Tags[Tags["YES"] = 53] = "YES";
        Tags[Tags["RESERVED_2"] = 54] = "RESERVED_2";
        Tags[Tags["RESERVED_3"] = 55] = "RESERVED_3";
        Tags[Tags["RESERVED_4"] = 56] = "RESERVED_4";
        Tags[Tags["FLOAT_128"] = 56] = "FLOAT_128";
        Tags[Tags["CANONICAL_UNDEF"] = 57] = "CANONICAL_UNDEF";
        Tags[Tags["FALSE"] = 58] = "FALSE";
        Tags[Tags["TRUE"] = 59] = "TRUE";
        /** @deprecated Reserved; use RESERVED_5 for metadata. */
        Tags[Tags["MANY"] = 60] = "MANY";
        Tags[Tags["RESERVED_5"] = 60] = "RESERVED_5";
        Tags[Tags["NEG_VARINT"] = 60] = "NEG_VARINT";
        Tags[Tags["PACKET_START"] = 61] = "PACKET_START";
        Tags[Tags["EXTEND"] = 62] = "EXTEND";
        Tags[Tags["PAD"] = 63] = "PAD";
        Tags[Tags["ARRAYREF_0"] = 64] = "ARRAYREF_0";
        Tags[Tags["ARRAYREF_1"] = 65] = "ARRAYREF_1";
        Tags[Tags["ARRAYREF_2"] = 66] = "ARRAYREF_2";
        Tags[Tags["ARRAYREF_3"] = 67] = "ARRAYREF_3";
        Tags[Tags["ARRAYREF_4"] = 68] = "ARRAYREF_4";
        Tags[Tags["ARRAYREF_5"] = 69] = "ARRAYREF_5";
        Tags[Tags["ARRAYREF_6"] = 70] = "ARRAYREF_6";
        Tags[Tags["ARRAYREF_7"] = 71] = "ARRAYREF_7";
        Tags[Tags["ARRAYREF_8"] = 72] = "ARRAYREF_8";
        Tags[Tags["ARRAYREF_9"] = 73] = "ARRAYREF_9";
        Tags[Tags["ARRAYREF_10"] = 74] = "ARRAYREF_10";
        Tags[Tags["ARRAYREF_11"] = 75] = "ARRAYREF_11";
        Tags[Tags["ARRAYREF_12"] = 76] = "ARRAYREF_12";
        Tags[Tags["ARRAYREF_13"] = 77] = "ARRAYREF_13";
        Tags[Tags["ARRAYREF_14"] = 78] = "ARRAYREF_14";
        Tags[Tags["ARRAYREF_15"] = 79] = "ARRAYREF_15";
        Tags[Tags["HASHREF_0"] = 80] = "HASHREF_0";
        Tags[Tags["HASHREF_1"] = 81] = "HASHREF_1";
        Tags[Tags["HASHREF_2"] = 82] = "HASHREF_2";
        Tags[Tags["HASHREF_3"] = 83] = "HASHREF_3";
        Tags[Tags["HASHREF_4"] = 84] = "HASHREF_4";
        Tags[Tags["HASHREF_5"] = 85] = "HASHREF_5";
        Tags[Tags["HASHREF_6"] = 86] = "HASHREF_6";
        Tags[Tags["HASHREF_7"] = 87] = "HASHREF_7";
        Tags[Tags["HASHREF_8"] = 88] = "HASHREF_8";
        Tags[Tags["HASHREF_9"] = 89] = "HASHREF_9";
        Tags[Tags["HASHREF_10"] = 90] = "HASHREF_10";
        Tags[Tags["HASHREF_11"] = 91] = "HASHREF_11";
        Tags[Tags["HASHREF_12"] = 92] = "HASHREF_12";
        Tags[Tags["HASHREF_13"] = 93] = "HASHREF_13";
        Tags[Tags["HASHREF_14"] = 94] = "HASHREF_14";
        Tags[Tags["HASHREF_15"] = 95] = "HASHREF_15";
        Tags[Tags["SHORT_BINARY_0"] = 96] = "SHORT_BINARY_0";
        Tags[Tags["SHORT_BINARY_1"] = 97] = "SHORT_BINARY_1";
        Tags[Tags["SHORT_BINARY_2"] = 98] = "SHORT_BINARY_2";
        Tags[Tags["SHORT_BINARY_3"] = 99] = "SHORT_BINARY_3";
        Tags[Tags["SHORT_BINARY_4"] = 100] = "SHORT_BINARY_4";
        Tags[Tags["SHORT_BINARY_5"] = 101] = "SHORT_BINARY_5";
        Tags[Tags["SHORT_BINARY_6"] = 102] = "SHORT_BINARY_6";
        Tags[Tags["SHORT_BINARY_7"] = 103] = "SHORT_BINARY_7";
        Tags[Tags["SHORT_BINARY_8"] = 104] = "SHORT_BINARY_8";
        Tags[Tags["SHORT_BINARY_9"] = 105] = "SHORT_BINARY_9";
        Tags[Tags["SHORT_BINARY_10"] = 106] = "SHORT_BINARY_10";
        Tags[Tags["SHORT_BINARY_11"] = 107] = "SHORT_BINARY_11";
        Tags[Tags["SHORT_BINARY_12"] = 108] = "SHORT_BINARY_12";
        Tags[Tags["SHORT_BINARY_13"] = 109] = "SHORT_BINARY_13";
        Tags[Tags["SHORT_BINARY_14"] = 110] = "SHORT_BINARY_14";
        Tags[Tags["SHORT_BINARY_15"] = 111] = "SHORT_BINARY_15";
        Tags[Tags["SHORT_BINARY_16"] = 112] = "SHORT_BINARY_16";
        Tags[Tags["SHORT_BINARY_17"] = 113] = "SHORT_BINARY_17";
        Tags[Tags["SHORT_BINARY_18"] = 114] = "SHORT_BINARY_18";
        Tags[Tags["SHORT_BINARY_19"] = 115] = "SHORT_BINARY_19";
        Tags[Tags["SHORT_BINARY_20"] = 116] = "SHORT_BINARY_20";
        Tags[Tags["SHORT_BINARY_21"] = 117] = "SHORT_BINARY_21";
        Tags[Tags["SHORT_BINARY_22"] = 118] = "SHORT_BINARY_22";
        Tags[Tags["SHORT_BINARY_23"] = 119] = "SHORT_BINARY_23";
        Tags[Tags["SHORT_BINARY_24"] = 120] = "SHORT_BINARY_24";
        Tags[Tags["SHORT_BINARY_25"] = 121] = "SHORT_BINARY_25";
        Tags[Tags["SHORT_BINARY_26"] = 122] = "SHORT_BINARY_26";
        Tags[Tags["SHORT_BINARY_27"] = 123] = "SHORT_BINARY_27";
        Tags[Tags["SHORT_BINARY_28"] = 124] = "SHORT_BINARY_28";
        Tags[Tags["SHORT_BINARY_29"] = 125] = "SHORT_BINARY_29";
        Tags[Tags["SHORT_BINARY_30"] = 126] = "SHORT_BINARY_30";
        Tags[Tags["SHORT_BINARY_31"] = 127] = "SHORT_BINARY_31";
    })(Tags = Sereal.Tags || (Sereal.Tags = {}));
})(Sereal || (Sereal = {}));
var Sereal;
(function (Sereal) {
    class Compression {
        static checkSize(length, limit) {
            if (length > limit)
                throw new Sereal.SerealException("uncompressed body length exceeds maxUncompressedSize " + limit);
        }
        static deflate(data) {
            if (Compression.native)
                return Compression.native.deflateSync(data);
            if (typeof Zlib === "undefined")
                throw new Sereal.SerealException("zlib encoding requires the bundled zlib.js");
            return new Zlib.Deflate(data).compress();
        }
        static inflate(data, size, limit) {
            Compression.checkSize(size, limit);
            // A DEFLATE copy emits at most 258 bytes and costs at least two bits.
            if (!size || size > 1032 * data.length)
                throw new Sereal.SerealException("impossible zlib body length");
            if (Compression.native) {
                var result = Compression.native.inflateSync(data, { maxOutputLength: size, info: true });
                if (result.buffer.length !== size || result.engine.bytesWritten !== data.length)
                    throw new Sereal.SerealException("zlib stream length mismatch");
                return result.buffer;
            }
            if (typeof Zlib === "undefined" || !Zlib.Inflate.decompressBounded)
                throw new Sereal.SerealException("zlib decoding requires the bundled zlib.js");
            return Zlib.Inflate.decompressBounded(data, size);
        }
        static zstdCompress(data) {
            if (!Compression.native || !Compression.native.zstdCompressSync)
                throw new Sereal.SerealException("Zstd requires Node.js with native Zstd support");
            return Compression.native.zstdCompressSync(data, { pledgedSrcSize: data.length });
        }
        static zstdDecompress(data, limit) {
            if (!Compression.native || !Compression.native.zstdDecompressSync)
                throw new Sereal.SerealException("Zstd requires Node.js with native Zstd support");
            var size = Compression.zstdFrameSize(data, limit);
            var params = {};
            params[Compression.native.constants.ZSTD_d_windowLogMax] =
                Math.min(31, Math.max(10, Math.ceil(Math.log(limit) / Math.LN2)));
            var body = Compression.native.zstdDecompressSync(data, { maxOutputLength: size, params: params });
            if (body.length !== size)
                throw new Sereal.SerealException("Zstd frame content size mismatch");
            return body;
        }
        static zstdFrameSize(data, limit) {
            if (data.length < 6 || data[0] !== 0x28 || data[1] !== 0xb5 || data[2] !== 0x2f || data[3] !== 0xfd)
                throw new Sereal.SerealException("invalid Zstd frame header");
            var flags = data[4];
            var singleSegment = (flags & 32) !== 0;
            var sizeBytes = [singleSegment ? 1 : 0, 2, 4, 8][flags >>> 6];
            var dictBytes = [0, 1, 2, 4][flags & 3];
            var pos = 5 + (singleSegment ? 0 : 1) + dictBytes;
            if (!sizeBytes || pos + sizeBytes > data.length)
                throw new Sereal.SerealException("missing Zstd frame content size");
            var size = sizeBytes === 2 ? 256 : 0;
            for (var i = 0; i < sizeBytes; i++)
                size += data[pos++] * Math.pow(256, i);
            Compression.checkSize(size, limit);
            if (!size)
                throw new Sereal.SerealException("empty Zstd body");
            // Node accepts concatenated frames. Sereal frames one body with one content size.
            var header;
            do {
                if (pos + 3 > data.length)
                    throw new Sereal.SerealException("truncated Zstd block header");
                header = data[pos] | (data[pos + 1] << 8) | (data[pos + 2] << 16);
                pos += 3;
                var blockType = (header >>> 1) & 3;
                if (blockType === 3)
                    throw new Sereal.SerealException("reserved Zstd block type");
                pos += blockType === 1 ? 1 : header >>> 3;
            } while (!(header & 1));
            if (flags & 4)
                pos += 4;
            if (pos !== data.length)
                throw new Sereal.SerealException("Zstd frame length mismatch");
            return size;
        }
    }
    Compression.DEFAULT_MAX_SIZE = 256 * 1024 * 1024;
    Compression.native = typeof module !== "undefined" && typeof module.require === "function"
        ? module.require("zlib") : null;
    Sereal.Compression = Compression;
    if (typeof module !== "undefined" && module.exports)
        module.exports = Sereal;
})(Sereal || (Sereal = {}));
var Sereal;
(function (Sereal) {
    /**
     * A wrapper for DataView that also handles its own position index
     */
    class DataReader {
        constructor(data) {
            this.view = DataReader.toDataView(data);
            this.pos = 0;
        }
        get view() { return this.dataView; }
        set view(view) {
            this.dataView = view;
            var buffer = view == null ? null : view.buffer;
            // A length-tracking DataView can change size while a cached byte view stays fixed.
            this.byteView = buffer == null || buffer.byteLength === 0 || buffer.resizable || buffer.growable
                ? DataReader.emptyBytes
                : new Uint8Array(buffer, view.byteOffset, view.byteLength);
        }
        get bytes() { return this.byteView; }
        readString(length) {
            // Short strings are built in place rather than from a new view.
            var pos = this.pos, bytes = this.byteView;
            if (length < 12 && length >= 0 && Number.isInteger(length)
                && pos >= 0 && Number.isInteger(pos) && pos + length <= bytes.length) {
                var s = "";
                for (var i = 0; i < length; i++)
                    s += String.fromCharCode(bytes[pos + i]);
                this.pos = pos + length;
                return s;
            }
            var arr = this.readBytes(length);
            var s = Sereal.Utils.bytesToString(arr);
            return s;
        }
        readFloat() {
            var val = this.view.getFloat32(this.pos, true); //little endian
            this.pos += 4;
            return val;
        }
        readDouble() {
            var val = this.view.getFloat64(this.pos, true); //little endian
            this.pos += 8;
            return val;
        }
        readInt32() { return this.readInt(); }
        asUint8Array() { return new Uint8Array(this.view.buffer, this.view.byteOffset, this.view.byteLength); }
        /**
         *  returns a new datareader from the current position until the rest of the data
         */
        toDataReader() {
            var view = new DataView(this.view.buffer, this.view.byteOffset + this.pos, this.view.byteLength - this.pos);
            return new DataReader(view);
        }
        readInt() {
            var value = this.view.getInt32(this.pos);
            this.pos += 4;
            return value;
        }
        readBytesTo(buf) {
            var arr = new Uint8Array(buf);
            for (var i = 0; i < arr.length; i++)
                arr[i] = this.readByte();
            return buf;
        }
        readByte() {
            var pos = this.pos;
            var byte = this.byteView[pos];
            var value = byte === undefined ? this.view.getUint8(pos) : byte;
            this.pos = pos + 1;
            return value;
        }
        readVarInt() {
            var value = this.readInteger();
            if (typeof value !== "number")
                throw new Sereal.SerealException("varint length or offset exceeds the safe integer range");
            return value;
        }
        readInteger() {
            var pos = this.pos;
            var byte = this.byteView[pos];
            if (byte < 128) {
                this.pos = pos + 1;
                return byte;
            }
            return this.readLongInteger();
        }
        readLongInteger() {
            var start = this.pos;
            var value = 0, scale = 1;
            for (var shift = 0; shift <= 63; shift += 7, scale *= 128) {
                var byte = this.readByte();
                if (shift === 63 && byte > 1)
                    throw new Sereal.SerealException("varint exceeds 64 bits");
                value += (byte & 127) * scale;
                if (byte < 128) {
                    if (value <= Sereal.Consts.MAX_SAFE_INTEGER)
                        return value;
                    if (typeof BigInt !== "function")
                        throw new Sereal.SerealException("integer exceeds the safe Number range and BigInt is unavailable");
                    var exact = BigInt(0);
                    for (var i = this.pos - 1; i >= start; i--)
                        exact = (exact << BigInt(7)) | BigInt(this.view.getUint8(i) & 127);
                    return exact;
                }
            }
            throw new Sereal.SerealException("varint exceeds 64 bits");
        }
        readBytes(length) {
            if (length == null)
                length = this.view.byteLength - this.pos;
            if (length < 0 || length > this.remaining())
                throw new Sereal.SerealException("byte length exceeds remaining input");
            var arr = new Uint8Array(this.view.buffer, this.view.byteOffset + this.pos, length);
            this.pos += length;
            return arr;
        }
        get absPos() {
            return this.view.byteOffset + this.pos;
        }
        toHex() {
            var list = [];
            for (var i = 0; i < this.view.byteLength; i++) {
                list.push(this.view.getUint8(i).toHex().padLeft(2, "0"));
            }
            return list.join(" ");
        }
        hasRemaining() { return this.remaining() > 0; }
        remaining() { return this.view.byteLength - this.pos; }
        static toDataView(data) {
            if (data instanceof DataView)
                return data;
            if (typeof (data) == "string")
                data = Sereal.Utils.stringToBytes(data);
            if (ArrayBuffer.isView(data))
                return new DataView(data.buffer, data.byteOffset, data.byteLength);
            if (data instanceof ArrayBuffer) {
                var buf = data;
                return new DataView(buf); //, 0, buf.byteLength
            }
            console.warn("unknown data", data);
            return null;
        }
    }
    DataReader.emptyBytes = new Uint8Array(0);
    Sereal.DataReader = DataReader;
})(Sereal || (Sereal = {}));
var Sereal;
(function (Sereal) {
    class Decoder {
        constructor(options = {}) {
            this.perlStyleObjects = false;
            this.prefer_latin1 = true;
            this.log = console;
            this.perlRefs = false;
            this.preservePadding = false;
            this.debug = false;
            // Nesting of arrays and hashes, the containers Perl counts. Each
            // level may also hold a REFN and a WEAKEN, which recurse here too,
            // so maxFrames bounds the recursion itself. It protects the stack,
            // not the depth policy, so a lower maxDepth never lowers it.
            this.maxDepth = 1000;
            this.depth = 0;
            this.maxFrames = 3 * 1000 + 16;
            this.frames = 0;
            this.version = 3;
            this.offsetBase = 0;
            this.valueStart = 0;
            this.protectedPayload = false;
            this.maxUncompressedSize = Sereal.Compression.DEFAULT_MAX_SIZE;
            this.binaryAsUint8Array = false;
            this.tagReaders = new Array(128);
            this.binaryAsUint8Array = !!options.binaryAsUint8Array;
            if (options.maxDepth != null) {
                var depth = options.maxDepth;
                if (Math.floor(depth) !== depth || depth < 1 || depth > 100000)
                    throw new Sereal.SerealException("maxDepth must be an integer from 1 to 100000");
                this.maxDepth = depth;
                this.maxFrames = 3 * Math.max(depth, 1000) + 16;
            }
            if (options.maxUncompressedSize != null) {
                var limit = options.maxUncompressedSize;
                if (Math.floor(limit) !== limit || limit < 0 || limit > Sereal.Consts.MAX_SAFE_INTEGER)
                    throw new Sereal.SerealException("maxUncompressedSize must be a nonnegative safe integer");
                this.maxUncompressedSize = limit;
            }
            if (options.checksumKey != null) {
                Sereal.Checksum.checkKey(options.checksumKey);
                this.checksumKey = new Uint8Array(options.checksumKey);
            }
            this.checksumPolicy = Sereal.Checksum.parsePolicy(options.checksumPolicy);
            if (options.requireChecksum && (this.checksumPolicy === Sereal.Checksum.Policy.Ignore ||
                this.checksumPolicy === Sereal.Checksum.Policy.IgnoreWarn))
                throw new Sereal.SerealException("requireChecksum conflicts with checksumPolicy ignore or ignore-warn");
            this.minChecksumMode = Math.max(Sereal.Checksum.requiredMode(this.checksumPolicy), options.requireChecksum ? 1 : 0);
            if (options.requireChecksum && this.checksumKey == null)
                throw new Sereal.SerealException("requireChecksum needs a checksumKey");
            if (this.minChecksumMode && this.checksumKey == null)
                throw new Sereal.SerealException("checksumPolicy requires a checksumKey");
            this.mapTagReaders();
        }
        init(data) {
            this.tracked = {};
            // A previous document may have failed partway through decoding.
            this.depth = 0;
            this.frames = 0;
            this.version = 3;
            this.offsetBase = 0;
            this.valueStart = 0;
            this.protectedPayload = false;
            if (data instanceof Sereal.DataReader)
                this.reader = data;
            else
                this.reader = new Sereal.DataReader(data);
        }
        decodeDocument(data) {
            try {
                return this._decodeDocument(data);
            }
            catch (e) {
                // report malformed input from DataView, RegExp etc. as our own exception
                if (e instanceof Sereal.SerealException)
                    throw e;
                throw new Sereal.SerealException(e && e.name ? e.name + ": " + e.message : String(e));
            }
        }
        _decodeDocument(data) {
            if (data != null) {
                this.init(data);
            }
            this.doc = new Sereal.SerealDocument();
            var doc = this.doc;
            doc.header = new Sereal.SerealDocumentHeader();
            var start = this.reader.pos;
            if (this.checksumKey != null) {
                // Authenticate and decode the same snapshot of caller-owned bytes.
                this.reader = new Sereal.DataReader(new Uint8Array(this.reader.asUint8Array()));
                this.reader.pos = start;
            }
            doc.header.magic = this.reader.readInt32();
            var versionAndType = this.reader.readByte();
            this.version = doc.header.version = versionAndType & 15;
            doc.header.type = (versionAndType & ~15) >> 4;
            if (this.version < 1 || this.version > 7)
                throw new Sereal.SerealException("unsupported protocol version " + this.version);
            if (doc.header.magic !== (this.version < 3 ? Sereal.Consts.MAGIC_OLD : Sereal.Consts.MAGIC))
                throw new Sereal.SerealException("bad magic for protocol version " + this.version);
            this.protectedPayload = this.version >= 6 && doc.header.type >= 8 && doc.header.type <= 12;
            if (this.minChecksumMode && !this.protectedPayload)
                throw new Sereal.SerealException("a keyed checksum is required");
            var type = this.protectedPayload ? doc.header.type - 8 : doc.header.type;
            doc.header.header_suffix_size = this.reader.readVarInt();
            var suffix;
            if (doc.header.header_suffix_size > 0) {
                if (doc.header.header_suffix_size > this.reader.remaining())
                    throw new Sereal.SerealException("header suffix extends past the end of the document");
                suffix = this.reader.readBytes(doc.header.header_suffix_size);
            }
            if (this.protectedPayload)
                doc.header.checksum_type = this.readChecksum(start);
            if (suffix != null && this.version >= 2) {
                doc.header.eight_bit_field = { value: suffix[0] };
                doc.header.eight_bit_field.has_user_metadata = (doc.header.eight_bit_field.value & 1) !== 0;
                if (doc.header.eight_bit_field.has_user_metadata)
                    doc.user_metadata = this.decodePayload(new Sereal.DataReader(suffix.subarray(1)), false, 0);
            }
            // v1 offsets count from the start of the document, as if a
            // decompressed body directly followed the header
            var headerLength = this.reader.pos;
            if (type === 3 && this.version >= 3) {
                doc.header.body_uncompressed_length = this.reader.readVarInt();
                doc.header.body_compressed_length = this.reader.readVarInt();
                var deflated = this.deflate();
                this.checkPayloadEnd(this.reader);
                doc.body = this.decodeDocumentBody(deflated, headerLength);
            }
            else if (type === 2 || (type === 1 && (this.version === 1 || this.protectedPayload)) ||
                (type === 4 && this.version >= 4)) {
                doc.header.body_compressed_length = type === 1 ? this.reader.remaining() : this.reader.readVarInt();
                var compressed = this.reader.readBytes(doc.header.body_compressed_length);
                var inflated = type === 4 ? Sereal.Compression.zstdDecompress(compressed, this.maxUncompressedSize)
                    : Sereal.Snappy.decompress(compressed, this.maxUncompressedSize);
                this.checkPayloadEnd(this.reader);
                doc.header.body_uncompressed_length = inflated.length;
                doc.body = this.decodeDocumentBody(inflated, headerLength);
            }
            else if (type === 0) {
                doc.body = this.decodeDocumentBody();
            }
            else {
                throw new Sereal.SerealException("unsupported document type " + doc.header.type + " for protocol version " + this.version);
            }
            return doc;
        }
        readChecksum(start) {
            if (this.checksumPolicy === Sereal.Checksum.Policy.Die && this.checksumKey == null)
                throw new Sereal.SerealException("keyed checksum envelope requires a checksumKey");
            var type = this.reader.readByte();
            var length = this.reader.readVarInt();
            var expectedLength = Sereal.Checksum.tagLength(type);
            if (expectedLength && length !== expectedLength)
                throw new Sereal.SerealException("invalid checksum length");
            var tagStart = this.reader.pos;
            var tag = this.reader.readBytes(length);
            var tagEnd = this.reader.pos;
            if (this.reader.readVarInt() !== this.reader.remaining())
                throw new Sereal.SerealException("checksummed payload length mismatch");
            if (this.checksumPolicy === Sereal.Checksum.Policy.IgnoreWarn)
                this.log.warn("Ignoring Sereal checksum authentication by request");
            if (this.checksumPolicy === Sereal.Checksum.Policy.Ignore || this.checksumPolicy === Sereal.Checksum.Policy.IgnoreWarn)
                return type;
            if (!expectedLength || this.checksumKey == null) {
                if (!this.minChecksumMode && this.checksumPolicy === Sereal.Checksum.Policy.VerifyIfAvailable) {
                    this.log.warn("Decoding checksummed Sereal document without authentication: no matching checksum key is configured");
                    return type;
                }
                throw new Sereal.SerealException("unsupported checksum type " + type);
            }
            if (type + 1 < this.minChecksumMode)
                throw new Sereal.SerealException("checksumPolicy requires checksum mode v" + this.minChecksumMode + " or higher");
            var bytes = this.reader.asUint8Array();
            var actual = Sereal.Checksum.digest(this.checksumKey, type, bytes.subarray(start, tagStart), bytes.subarray(tagEnd));
            var difference = 0;
            for (var i = 0; i < length; i++)
                difference |= tag[i] ^ actual[i];
            if (difference)
                throw new Sereal.SerealException("checksum verification failed");
            return type;
        }
        checkPayloadEnd(reader) {
            if (this.protectedPayload && reader.remaining())
                throw new Sereal.SerealException("checksummed payload contains trailing bytes");
        }
        decodeDocumentBody(data, headerLength) {
            var offsetBase = this.version === 1 ? (data == null || headerLength == null ? this.reader.pos : headerLength) - 1 : 0;
            var body = data == null ? this.reader.toDataReader() : new Sereal.DataReader(data);
            return this.decodePayload(body, true, offsetBase);
        }
        decodePayload(body, isBody, offsetBase) {
            var dec = new Decoder();
            dec.init(body);
            dec.version = this.version;
            dec.binaryAsUint8Array = this.binaryAsUint8Array;
            dec.maxDepth = this.maxDepth;
            dec.maxFrames = this.maxFrames;
            dec.offsetBase = offsetBase;
            if (isBody && dec.version === 7)
                dec.readDeclaration();
            dec.valueStart = body.pos;
            var result = dec.read();
            if (isBody)
                this.checkPayloadEnd(body);
            return result;
        }
        readDeclaration() {
            if (this.reader.remaining() < 2)
                return;
            var start = this.reader.pos;
            if (this.reader.readByte() !== Sereal.Tags.EXTEND || this.reader.readByte() !== 1) {
                this.reader.pos = start;
                return;
            }
            var payload = new Sereal.DataReader(this.reader.readBytes(this.reader.readVarInt()));
            if (payload.readVarInt() !== 1 || payload.remaining() !== 2)
                throw new Sereal.SerealException("invalid declaration kind or descriptor length");
            // opaque (127) and unknown layouts are rejected by default, as Perl and Go do;
            // known ones are accepted because no LONG_DOUBLE value is ever read
            var format = payload.readByte() & 127;
            if (format < 1 || format > 4 || payload.readByte() === 0)
                throw new Sereal.SerealException("unsupported native LONG_DOUBLE descriptor (format " + format + ")");
        }
        requireVersion(version, tag) {
            if (this.version < version)
                throw new Sereal.SerealException(tag + " requires protocol version " + version);
        }
        read() {
            var byte = this.reader.readByte();
            // PAD only precedes a value: skip a run of them without recursing
            var pads = 0;
            while (byte === Sereal.Tags.PAD) {
                pads++;
                byte = this.reader.readByte();
            }
            var tag = byte;
            var trackPos = null;
            if ((byte & Sereal.Consts.TRACK_FLAG) != 0) {
                tag = byte & ~Sereal.Consts.TRACK_FLAG;
                trackPos = this.reader.pos + this.offsetBase;
            }
            if (this.debug)
                this.log.debug("reading", { tag: tag, tagName: Sereal.Tags[tag], absPos: this.reader.absPos, trackPos });
            var func = this.tagReaders[tag];
            if (func == null)
                throw new Sereal.SerealException("Tag not supported: " + tag);
            var container = tag === Sereal.Tags.ARRAY || tag === Sereal.Tags.HASH
                || (tag >= Sereal.Tags.ARRAYREF_0 && tag <= Sereal.Tags.ARRAYREF_15)
                || (tag >= Sereal.Tags.HASHREF_0 && tag <= Sereal.Tags.HASHREF_15);
            if (container && ++this.depth > this.maxDepth)
                throw new Sereal.SerealException("nesting deeper than " + this.maxDepth);
            if (++this.frames > this.maxFrames)
                throw new Sereal.SerealException("nesting deeper than " + this.maxDepth);
            var out = func.call(this, tag, trackPos);
            this.frames--;
            if (container)
                this.depth--;
            if (trackPos != null) // we double-track arrays ATM (but they just overwrite)
                this.track(trackPos, out);
            if (this.debug)
                this.log.debug("read", { tag: Sereal.Tags[tag], value: out, pos: this.reader.pos, trackPos, });
            if (this.preservePadding)
                while (pads-- > 0)
                    out = new Sereal.Padded(out);
            return out;
        }
        deflate() {
            var arr = this.reader.readBytes(this.doc.header.body_compressed_length);
            return Sereal.Compression.inflate(arr, this.doc.header.body_uncompressed_length, this.maxUncompressedSize);
        }
        read_weaken() {
            //this.log.debug("Weakening the next thing");
            // so the next thing HAS to be a ref (afaict) which means we can track it
            var value = this.read();
            var placeHolder = value instanceof Sereal.PerlReference ? value : new Sereal.PerlReference(value);
            var /*WeakReference<PerlReference>*/ wref = new Sereal.WeakReference(placeHolder);
            return wref;
        }
        read_alias() {
            var alias = new Sereal.Alias(this.read_tracked_item());
            return alias;
        }
        read_object_v() {
            var className = this.read_tracked_item();
            if (typeof className !== "string")
                throw new Sereal.SerealException("invalid OBJECTV class name");
            return this.perlObject(className, this.read());
        }
        // Perl blesses every regexp into Regexp, which a RegExp already says.
        perlObject(className, structure) {
            if (className === "Regexp" && structure instanceof RegExp)
                return structure;
            return new Sereal.PerlObject(className, structure);
        }
        read_refp() {
            var offset_prev = this.read_varint();
            var prv_value = this.getTracked(offset_prev);
            var prev = this.perlRefs ? new Sereal.PerlReference(prv_value) : prv_value;
            return prev;
        }
        read_refn() {
            var out = this.read();
            if (this.perlRefs)
                out = new Sereal.PerlReference(out);
            return out;
        }
        read_double() {
            var d = this.reader.readDouble();
            return d;
        }
        read_array(tag, trackPos) {
            var length = this.read_varint();
            return this._read_array(length, trackPos);
        }
        /**
         * if tag == 0, next is varint for number of elements, otherwise lower 4 bits are length
         *
         * @param tag lower 4 bits is length or 0 for next varint is length
         * @param track we might need to track since array elements could refer to us
         */
        read_array_ref(tag, trackPos) {
            var length = tag & 15;
            return this._read_array(length, trackPos);
        }
        _read_array(length, trackPos) {
            if (length > this.reader.remaining())
                throw new Sereal.SerealException("array count exceeds remaining input");
            var arr = new Array(length);
            if (trackPos != null)
                this.track(trackPos, arr);
            for (var i = 0; i < length; i++) {
                arr[i] = this.read();
                if (this.debug)
                    this.log.debug("Read array element ", i, arr[i]);
            }
            return arr;
        }
        read_binary() {
            var length = this.read_varint();
            return this.readBinaryBytes(length);
        }
        read_hash(tag, trackPos) {
            var num_keys = this.read_varint();
            return this._read_hash(num_keys, trackPos);
        }
        read_hash_ref(tag, trackPos) {
            var num_keys = tag & 15;
            return this._read_hash(num_keys, trackPos);
        }
        _read_hash(num_keys, trackPos) {
            if (num_keys > Math.floor(this.reader.remaining() / 2))
                throw new Sereal.SerealException("hash count exceeds remaining input");
            var hash = {};
            if (trackPos != null)
                this.track(trackPos, hash);
            if (this.debug)
                this.log.debug("Reading ", num_keys, " hash elements");
            for (var i = 0; i < num_keys; i++) {
                var key = this.readHashKey();
                var val = this.read();
                // Assignment to a key the prototype chain has would set
                // __proto__, call a setter or fail on a frozen prototype, so
                // only keys that are new or already own are assigned.
                if (!(key in hash) || Object.prototype.hasOwnProperty.call(hash, key))
                    hash[key] = val;
                else
                    Object.defineProperty(hash, key, { value: val, enumerable: true, writable: true, configurable: true });
            }
            return hash;
        }
        // Reads a SHORT_BINARY or STR_UTF8 key, or a COPY of one, without
        // the general read(), which would accept it the same way; anything
        // else goes through read().
        readHashKey() {
            var reader = this.reader, bytes = reader.bytes, pos = reader.pos;
            if (pos < bytes.length && this.frames < this.maxFrames && !this.debug) {
                var tag = bytes[pos];
                if ((tag >= Sereal.Consts.SHORT_BINARY_LOW && tag <= Sereal.Consts.SHORT_BINARY_HIGH) || tag === Sereal.Tags.STR_UTF8) {
                    reader.pos = pos + 1;
                    return this.readKeyString(tag);
                }
                if (tag === Sereal.Tags.COPY) {
                    reader.pos = pos + 1;
                    var copyPos = this.copyPosition(pos);
                    var target = bytes[copyPos] & ~Sereal.Consts.TRACK_FLAG;
                    if ((target >= Sereal.Consts.SHORT_BINARY_LOW || target === Sereal.Tags.STR_UTF8) &&
                        Decoder.copyFits(bytes, copyPos + 1, target, pos)) {
                        var resume = reader.pos;
                        reader.pos = copyPos + 1;
                        var key = this.readKeyString(target);
                        reader.pos = resume;
                        return key;
                    }
                    reader.pos = pos;
                }
            }
            return this.readText("hash key");
        }
        // Reads the body of a SHORT_BINARY or STR_UTF8 tag at reader.pos.
        readKeyString(tag) {
            var reader = this.reader, utf8 = tag === Sereal.Tags.STR_UTF8;
            var length = utf8 ? reader.readVarInt() : tag & Sereal.Consts.MASK_SHORT_BINARY_LEN;
            if (length > reader.remaining())
                reader.readBytes(length); // throws
            var start = reader.pos;
            reader.pos = start + length;
            return Decoder.keyString(reader.bytes, start, length, utf8);
        }
        static keyString(bytes, start, length, utf8) {
            if (length > 16)
                return Decoder.makeKey(bytes, start, length, utf8);
            var h = utf8 ? 0x9e3779b9 : 0x811c9dc5;
            for (var i = 0; i < length; i++)
                h = Math.imul(h ^ bytes[start + i], 0x01000193);
            var slot = (h ^ (h >>> 13)) & 4095;
            var entry = Decoder.keyCache[slot];
            if (entry !== undefined && entry.utf8 === utf8 && entry.bytes.length === length) {
                var cached = entry.bytes;
                for (var i = 0; i < length; i++)
                    if (cached[i] !== bytes[start + i])
                        break;
                if (i === length)
                    return entry.key;
            }
            var key = Decoder.makeKey(bytes, start, length, utf8);
            Decoder.keyCache[slot] = { bytes: bytes.slice(start, start + length), utf8: utf8, key: key };
            return key;
        }
        static makeKey(bytes, start, length, utf8) {
            if (utf8)
                return Decoder.decodeUTF8(bytes.subarray(start, start + length));
            if (length < 12) {
                var s = "";
                for (var i = 0; i < length; i++)
                    s += String.fromCharCode(bytes[start + i]);
                return s;
            }
            return Sereal.Utils.bytesToString(bytes.subarray(start, start + length));
        }
        read_varint() {
            var x = this.reader.readVarInt();
            return x;
        }
        read_pos(tag) {
            return tag;
        }
        read_neg(tag) {
            return tag - 32;
        }
        read_pad() {
            var res = this.read();
            if (this.preservePadding)
                return new Sereal.Padded(res);
            return res;
        }
        /** Read a short binary ISO-8859-1 (latin1) string, the lower bits of the tag hold the length */
        read_short_binary(tag) {
            var length = tag & Sereal.Consts.MASK_SHORT_BINARY_LEN;
            return this.readBinaryBytes(length);
        }
        readBinaryBytes(length) {
            return this.binaryAsUint8Array ? new Uint8Array(this.reader.readBytes(length)) : this.reader.readString(length);
        }
        readText(role) {
            var value = this.read();
            if (typeof value === "string")
                return value;
            if (value instanceof Uint8Array)
                return Sereal.Utils.bytesToString(value);
            throw new Sereal.SerealException(role + " is not a string");
        }
        read_UTF8() {
            var length = this.read_varint();
            return Decoder.decodeUTF8(this.reader.readBytes(length));
        }
        static decodeUTF8(bytes) {
            var length = bytes.length;
            // TextDecoder costs more per call than building a short ASCII
            // string a character at a time.
            if (length < 12) {
                var s = "";
                for (var i = 0; i < length; i++) {
                    var c = bytes[i];
                    if (c > 127)
                        break;
                    s += String.fromCharCode(c);
                }
                if (i === length)
                    return s;
            }
            if (Decoder.utf8Decoder != null) {
                try {
                    return Decoder.utf8Decoder.decode(bytes);
                }
                catch (e) {
                    // fall through so malformed input fails as it always has
                }
            }
            var escaped = [];
            for (var i = 0; i < length; i++)
                escaped.push("%" + (bytes[i] + 256).toString(16).slice(1));
            return decodeURIComponent(escaped.join(""));
        }
        read_zigzag() {
            var n = this.reader.readInteger();
            if (typeof n === "number")
                return n % 2 ? -(n + 1) / 2 : n / 2;
            var value = (n >> BigInt(1)) ^ (-(n & BigInt(1)));
            var max = BigInt(Sereal.Consts.MAX_SAFE_INTEGER);
            return value >= -max && value <= max ? Number(value) : value;
        }
        read_neg_varint() {
            this.requireVersion(6, "NEG_VARINT");
            var magnitude = this.reader.readInteger();
            if (magnitude === 0 || (typeof magnitude !== "number" && magnitude > (BigInt(1) << BigInt(63))))
                throw new Sereal.SerealException("NEG_VARINT magnitude out of range");
            return -magnitude;
        }
        read_extend() {
            this.requireVersion(6, "EXTEND");
            var id = this.reader.readByte();
            if (id === 1)
                throw new Sereal.SerealException("declaration is only allowed before the v7 body value");
            if (id === 255)
                return undefined;
            if (id !== 38 && id !== 39)
                throw new Sereal.SerealException("unsupported extended tag " + id);
            var vstring = Sereal.VString.parse(this.reader.readString(this.reader.readVarInt()));
            if ((id === 39) !== /[^\x00-\x7f]/.test(vstring.value))
                throw new Sereal.SerealException("invalid v-string encoding");
            return vstring;
        }
        read_regex() {
            var flags;
            var regex = this.readText("REGEXP pattern");
            // now read modifiers
            var tag = this.reader.readByte();
            if ((tag & Sereal.Consts.SHORT_BINARY_LOW) == Sereal.Consts.SHORT_BINARY_LOW) {
                var length = tag & Sereal.Consts.MASK_SHORT_BINARY_LEN;
                flags = this.reader.readString(length);
            }
            else {
                throw new Sereal.SerealException("Expecting SHORT_BINARY for modifiers of regexp, got: " + tag);
            }
            // i, m and s mean the same in Perl and JavaScript. JavaScript's \w
            // and \d are always ASCII, which is Perl's a; a pattern marked u or
            // l keeps those ASCII rules. Its \s matches Unicode spaces, so under
            // a it is narrowed to ASCII. n makes unnamed groups non-capturing.
            // d and p do not change what matches. JavaScript has nothing like x
            // or xx, so they are refused.
            if (!/^[imspadlun]*$/.test(flags))
                throw new Sereal.SerealException("unsupported regular expression modifiers '" + flags + "'");
            var jsFlags = "";
            "ims".split("").forEach(function (f) { if (flags.indexOf(f) >= 0)
                jsFlags += f; });
            if (flags.indexOf("n") >= 0 || flags.indexOf("a") >= 0)
                regex = Decoder.rewritePerlPattern(regex, flags.indexOf("n") >= 0, flags.indexOf("a") >= 0);
            return new RegExp(regex, jsFlags);
        }
        // Rewrites a Perl pattern for JavaScript: with noCapture, unnamed
        // groups become (?:...) as under Perl's n; with asciiSpace, \s and \S
        // use Perl's ASCII space rules. Inside a class \s becomes the ASCII
        // list and \S is rejected because it cannot be substituted there.
        static rewritePerlPattern(pattern, noCapture, asciiSpace) {
            var SPACES = "\\t\\n\\v\\f\\r ";
            var out = "", i = 0, n = pattern.length, inClass = false;
            while (i < n) {
                var c = pattern.charAt(i);
                if (c === "\\") {
                    var e = pattern.charAt(i + 1);
                    if (asciiSpace && e === "s")
                        out += inClass ? SPACES : "[" + SPACES + "]";
                    else if (asciiSpace && e === "S") {
                        if (inClass)
                            throw new Sereal.SerealException("Perl /a with \\S inside a character class is unsupported");
                        out += "[^" + SPACES + "]";
                    }
                    else
                        out += pattern.substr(i, 2);
                    i += 2;
                    continue;
                }
                if (inClass) {
                    if (c === "[" && pattern.charAt(i + 1) === ":") {
                        var end = pattern.indexOf(":]", i + 2);
                        if (end >= 0) {
                            out += pattern.substring(i, end + 2);
                            i = end + 2;
                            continue;
                        }
                    }
                    if (c === "]")
                        inClass = false;
                    out += c;
                    i++;
                    continue;
                }
                if (c === "[") {
                    inClass = true;
                    out += c;
                    i++;
                    if (pattern.charAt(i) === "^") {
                        out += "^";
                        i++;
                    }
                    // Perl reads a leading ] as literal; JavaScript ends the class
                    if (pattern.charAt(i) === "]") {
                        out += "\\]";
                        i++;
                    }
                    continue;
                }
                out += c;
                if (noCapture && c === "(" && i + 1 < n && "?*".indexOf(pattern.charAt(i + 1)) < 0)
                    out += "?:";
                else if (noCapture && c === "(" && i + 1 >= n)
                    out += "?:";
                i++;
            }
            return out;
        }
        read_object() {
            var position = this.reader.pos + this.offsetBase + 1;
            var className = this.readText("OBJECT class name");
            this.track(position, className);
            var structure = this.read();
            if (className === "Regexp" && structure instanceof RegExp)
                return structure;
            if (!this.perlStyleObjects && structure !== null && typeof structure === "object") {
                try {
                    return this.bless(this.getClassByName(className), structure);
                }
                catch (e) {
                    return new Sereal.PerlObject(className, structure);
                }
            }
            return new Sereal.PerlObject(className, structure);
        }
        read_tracked_item() {
            var offset = this.read_varint();
            return this.getTracked(offset);
        }
        track(pos, val) {
            if (this.debug)
                this.log.debug("track_stuff", "Saving ", val, " at offset ", pos);
            var ref = val; // autoboxing ftw
            var key = pos.toString();
            this.tracked[key] = ref;
        }
        getTracked(pos) {
            var key = pos.toString();
            if (!this.tracked.hasOwnProperty(key))
                throw new Error("tracked object not found");
            var val = this.tracked[pos];
            return val;
        }
        // Reads the offset after the COPY tag at tagPos and returns the
        // position of the earlier tag it names.
        copyPosition(tagPos) {
            var offset = this.read_varint();
            var copyPos = offset - this.offsetBase - 1;
            if (copyPos < this.valueStart || copyPos >= tagPos)
                throw new Sereal.SerealException("COPY offset " + offset + " is not before the COPY tag");
            return copyPos;
        }
        read_copy() {
            var tagPos = this.reader.pos - 1;
            var copyPos = this.copyPosition(tagPos);
            var original = this.reader;
            var tag = original.view.getUint8(copyPos) & ~Sereal.Consts.TRACK_FLAG;
            var readString;
            if (tag >= Sereal.Consts.SHORT_BINARY_LOW && tag <= Sereal.Consts.SHORT_BINARY_HIGH)
                readString = this.read_short_binary;
            else if (tag === Sereal.Tags.BINARY)
                readString = this.read_binary;
            else if (tag === Sereal.Tags.STR_UTF8)
                readString = this.read_UTF8;
            else
                throw new Sereal.SerealException("COPY target " + (copyPos + this.offsetBase + 1) + " is not a string");
            // A COPY reads only the earlier string, leaving tracking to the COPY tag itself.
            // When the string ends before the COPY tag, read it in place.
            var bytes = original.bytes;
            if (tagPos < bytes.length && Decoder.copyFits(bytes, copyPos + 1, tag, tagPos)) {
                var resume = original.pos;
                original.pos = copyPos + 1;
                try {
                    return readString.call(this, tag);
                }
                finally {
                    original.pos = resume;
                }
            }
            this.reader = new Sereal.DataReader(original.asUint8Array().subarray(copyPos + 1, tagPos));
            try {
                return readString.call(this, tag);
            }
            finally {
                this.reader = original;
            }
        }
        // Whether the string body of a tag, starting at pos, with its length
        // varint for BINARY and STR_UTF8, ends at or before end.
        static copyFits(bytes, pos, tag, end) {
            if (tag >= Sereal.Consts.SHORT_BINARY_LOW)
                return pos + (tag & Sereal.Consts.MASK_SHORT_BINARY_LEN) <= end;
            var length = 0, scale = 1;
            for (var i = 0; i < 8 && pos < end; i++, scale *= 128) {
                var byte = bytes[pos++];
                length += (byte & 127) * scale;
                if (byte < 128)
                    return pos + length <= end;
            }
            return false;
        }
        getClassByName(name) {
            throw new Error();
        }
        bless(ctor, obj) {
            throw new Error();
        }
        mapTagReaders() {
            this.tagReaders[Sereal.Tags.POS_0] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_1] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_2] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_3] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_4] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_5] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_6] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_7] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_8] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_9] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_10] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_11] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_12] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_13] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_14] = this.read_pos;
            this.tagReaders[Sereal.Tags.POS_15] = this.read_pos;
            this.tagReaders[Sereal.Tags.NEG_16] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_15] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_14] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_13] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_12] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_11] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_10] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_9] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_8] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_7] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_6] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_5] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_4] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_3] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_2] = this.read_neg;
            this.tagReaders[Sereal.Tags.NEG_1] = this.read_neg;
            this.tagReaders[Sereal.Tags.VARINT] = () => this.reader.readInteger();
            this.tagReaders[Sereal.Tags.ZIGZAG] = this.read_zigzag;
            this.tagReaders[Sereal.Tags.NEG_VARINT] = this.read_neg_varint;
            this.tagReaders[Sereal.Tags.EXTEND] = this.read_extend;
            this.tagReaders[Sereal.Tags.DOUBLE] = this.read_double;
            this.tagReaders[Sereal.Tags.FLOAT] = () => this.reader.readFloat();
            this.tagReaders[Sereal.Tags.FLOAT_128] = () => {
                this.requireVersion(5, "FLOAT_128");
                return new Sereal.Float128(new Uint8Array(this.reader.readBytes(16)));
            };
            this.tagReaders[Sereal.Tags.LONG_DOUBLE] = () => { throw new Sereal.SerealException("native LONG_DOUBLE is unsupported"); };
            this.tagReaders[Sereal.Tags.TRUE] = () => true;
            this.tagReaders[Sereal.Tags.FALSE] = () => false;
            this.tagReaders[Sereal.Tags.YES] = () => { this.requireVersion(5, "YES"); return true; };
            this.tagReaders[Sereal.Tags.NO] = () => { this.requireVersion(5, "NO"); return false; };
            this.tagReaders[Sereal.Tags.UNDEF] = () => null;
            this.tagReaders[Sereal.Tags.CANONICAL_UNDEF] = () => { this.requireVersion(3, "CANONICAL_UNDEF"); return undefined; };
            this.tagReaders[Sereal.Tags.BINARY] = this.read_binary;
            this.tagReaders[Sereal.Tags.STR_UTF8] = this.read_UTF8;
            this.tagReaders[Sereal.Tags.REFN] = this.read_refn;
            this.tagReaders[Sereal.Tags.REFP] = this.read_refp;
            this.tagReaders[Sereal.Tags.OBJECT] = this.read_object;
            this.tagReaders[Sereal.Tags.OBJECTV] = this.read_object_v;
            this.tagReaders[Sereal.Tags.OBJECT_FREEZE] = this.read_object; //TODO: properly support freeze objects - invoke 'thaw'
            this.tagReaders[Sereal.Tags.OBJECTV_FREEZE] = this.read_object_v; //TODO: properly support freeze objects - invoke 'thaw'
            this.tagReaders[Sereal.Tags.COPY] = this.read_copy;
            this.tagReaders[Sereal.Tags.ALIAS] = this.read_alias;
            this.tagReaders[Sereal.Tags.WEAKEN] = this.read_weaken;
            this.tagReaders[Sereal.Tags.REGEXP] = this.read_regex;
            this.tagReaders[Sereal.Tags.PAD] = this.read_pad;
            this.tagReaders[Sereal.Tags.HASH] = this.read_hash;
            this.tagReaders[Sereal.Tags.ARRAY] = this.read_array;
            this.tagReaders[Sereal.Tags.ARRAYREF_0] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_1] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_2] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_3] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_4] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_5] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_6] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_7] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_8] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_9] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_10] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_11] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_12] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_13] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_14] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.ARRAYREF_15] = this.read_array_ref;
            this.tagReaders[Sereal.Tags.HASHREF_0] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_1] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_2] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_3] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_4] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_5] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_6] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_7] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_8] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_9] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_10] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_11] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_12] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_13] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_14] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.HASHREF_15] = this.read_hash_ref;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_0] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_1] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_2] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_3] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_4] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_5] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_6] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_7] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_8] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_9] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_10] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_11] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_12] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_13] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_14] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_15] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_16] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_17] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_18] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_19] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_20] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_21] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_22] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_23] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_24] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_25] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_26] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_27] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_28] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_29] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_30] = this.read_short_binary;
            this.tagReaders[Sereal.Tags.SHORT_BINARY_31] = this.read_short_binary;
        }
    }
    // Recently seen short keys, by their bytes. Handing V8 the same
    // string again lets it skip building and interning a new one.
    Decoder.keyCache = new Array(4096);
    // Fatal TextDecoder accepts exactly the UTF-8 that decodeURIComponent
    // does; ignoreBOM keeps a leading U+FEFF in the string.
    Decoder.utf8Decoder = (function () {
        try {
            return typeof TextDecoder === "function" ? new TextDecoder("utf-8", { fatal: true, ignoreBOM: true }) : null;
        }
        catch (e) {
            return null;
        }
    })();
    Sereal.Decoder = Decoder;
})(Sereal || (Sereal = {}));
var Sereal;
(function (Sereal) {
    class Encoder {
        constructor(protocolVersion = 7, compression = "raw", options = {}) {
            this.protocolVersion = protocolVersion;
            this.compression = compression;
            if (Math.floor(protocolVersion) !== protocolVersion || protocolVersion < 1 || protocolVersion > 7)
                throw new Sereal.SerealException("protocolVersion must be an integer from 1 to 7");
            if (compression !== "raw" && compression !== "snappy" &&
                !(compression === "zlib" && protocolVersion >= 3) && !(compression === "zstd" && protocolVersion >= 4))
                throw new Sereal.SerealException("unsupported compression for protocol version " + protocolVersion);
            this.checksumType = options.checksumType == null ? 2 : options.checksumType;
            if (!Sereal.Checksum.tagLength(this.checksumType))
                throw new Sereal.SerealException("checksumType must be 0, 1 or 2");
            if (options.checksumKey != null) {
                if (protocolVersion < 6)
                    throw new Sereal.SerealException("keyed checksums require protocol version 6 or later");
                Sereal.Checksum.checkKey(options.checksumKey);
                this.checksumKey = new Uint8Array(options.checksumKey);
            }
            var minChecksumMode = Sereal.Checksum.requiredMode(Sereal.Checksum.parsePolicy(options.checksumPolicy));
            if (minChecksumMode && this.checksumKey == null)
                throw new Sereal.SerealException("checksumPolicy requires a checksumKey");
            if (this.checksumType + 1 < minChecksumMode)
                throw new Sereal.SerealException("checksumPolicy requires checksum mode v" + minChecksumMode + " or higher");
        }
        encode(value, metadata) {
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
                    throw new Sereal.SerealException("header metadata requires protocol version 2 or later");
                var header = new WriteBuffer();
                new BodyWriter(this.protocolVersion, 1, header).write(metadata, 0);
                packet.writeVarint(header.length + 1);
                packet.writeByte(1);
                packet.writeBytes(header.bytes());
            }
            else {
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
            var bytes = body.bytes();
            var framing = new WriteBuffer(16);
            if (type === 3) {
                var inflatedLength = bytes.length;
                bytes = Sereal.Compression.deflate(bytes);
                framing.writeVarint(inflatedLength);
                framing.writeVarint(bytes.length);
            }
            else if (type === 2 || type === 4) {
                bytes = type === 2 ? Sereal.Snappy.compress(bytes) : Sereal.Compression.zstdCompress(bytes);
                framing.writeVarint(bytes.length);
            }
            if (this.checksumKey != null) {
                packet.writeByte(this.checksumType);
                packet.writeByte(Sereal.Checksum.tagLength(this.checksumType));
                var size = new WriteBuffer(16);
                size.writeVarint(framing.length + bytes.length);
                var sizeBytes = size.bytes();
                var tag = Sereal.Checksum.digest(this.checksumKey, this.checksumType, packet.bytes(), sizeBytes, framing.bytes(), bytes);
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
    Sereal.Encoder = Encoder;
    const textEncoder = typeof TextEncoder === "function" ? new TextEncoder() : null;
    const nonAscii = /[^\x00-\x7f]/;
    const minimumInt64 = -(1n << 63n);
    const uint64Limit = 1n << 64n;
    function utf8Length(value) {
        if (!nonAscii.test(value))
            return value.length;
        var length = value.length;
        for (var i = 0; i < value.length; i++) {
            var code = value.charCodeAt(i);
            if (code < 0x80)
                continue;
            if (code < 0x800) {
                length++;
            }
            else if (code < 0xd800 || code > 0xdfff) {
                length += 2;
            }
            else {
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
    function varintLength(value) {
        var length = 1;
        while (value >= 128) {
            value = Math.floor(value / 128);
            length++;
        }
        return length;
    }
    class WriteBuffer {
        constructor(capacity = 128) {
            this.length = 0;
            this.storage = new Uint8Array(capacity);
        }
        reserve(count) {
            var required = this.length + count;
            if (required <= this.storage.length)
                return;
            var next = new Uint8Array(Math.max(required, this.storage.length * 2));
            next.set(this.storage.subarray(0, this.length));
            this.storage = next;
            this.doubles = null;
        }
        writeByte(value) {
            this.reserve(1);
            this.storage[this.length++] = value;
        }
        writeVarint(value) {
            this.reserve(8);
            var position = this.length;
            while (value >= 128) {
                this.storage[position++] = (value & 127) | 128;
                value = Math.floor(value / 128);
            }
            this.storage[position++] = value;
            this.length = position;
        }
        writeBigVarint(value) {
            this.reserve(10);
            var position = this.length;
            while (value >= 128n) {
                this.storage[position++] = Number(value & 127n) | 128;
                value >>= 7n;
            }
            this.storage[position++] = Number(value);
            this.length = position;
        }
        writeDouble(value) {
            this.reserve(8);
            if (this.doubles == null)
                this.doubles = new DataView(this.storage.buffer);
            this.doubles.setFloat64(this.length, value, true);
            this.length += 8;
        }
        writeBytes(bytes) {
            this.reserve(bytes.length);
            this.storage.set(bytes, this.length);
            this.length += bytes.length;
        }
        writeUTF8(value, length) {
            this.reserve(length);
            textEncoder.encodeInto(value, this.storage.subarray(this.length, this.length + length));
            this.length += length;
        }
        trackTag(position) {
            this.storage[position] |= Sereal.Consts.TRACK_FLAG;
        }
        bytes() {
            return this.storage.subarray(0, this.length);
        }
        finish() {
            return this.length === this.storage.length ? this.storage : this.storage.slice(0, this.length);
        }
    }
    class BodyWriter {
        constructor(version, firstOffset, data) {
            this.version = version;
            this.data = data;
            this.tracked = new WeakMap();
            // Offsets are relative to the body even when the buffer already holds the header.
            this.offsetAdjustment = firstOffset - data.length;
        }
        write(value, depth) {
            if (depth >= 300)
                throw new Sereal.SerealException("nesting exceeds the encoder limit");
            if (value == null) {
                this.data.writeByte(Sereal.Tags.UNDEF);
            }
            else if (typeof value === "boolean") {
                this.data.writeByte(this.version >= 5 ? (value ? Sereal.Tags.YES : Sereal.Tags.NO) : (value ? Sereal.Tags.TRUE : Sereal.Tags.FALSE));
            }
            else if (typeof value === "number") {
                if (Math.floor(value) === value && Math.abs(value) <= Sereal.Consts.MAX_SAFE_INTEGER && 1 / value !== -Infinity)
                    this.writeInteger(value);
                else {
                    this.data.writeByte(Sereal.Tags.DOUBLE);
                    this.data.writeDouble(value);
                }
            }
            else if (typeof value === "bigint") {
                if (value < minimumInt64 || value >= uint64Limit)
                    throw new Sereal.SerealException("integer outside the Sereal 64-bit range");
                this.writeInteger(value);
            }
            else if (typeof value === "string") {
                this.writeString(value);
            }
            else if (value instanceof Sereal.Alias) {
                this.write(value.obj, depth + 1);
            }
            else if (value instanceof Sereal.Float128) {
                if (this.version < 5 || value.wireBytes.length !== 16)
                    throw new Sereal.SerealException("FLOAT_128 requires 16 bytes and protocol version 5 or later");
                this.data.writeByte(Sereal.Tags.FLOAT_128);
                this.data.writeBytes(value.wireBytes);
            }
            else if (value instanceof Sereal.VString) {
                if (this.version < 6)
                    throw new Sereal.SerealException("v-strings require protocol version 6 or later");
                var vstring = Sereal.VString.parse(value.spelling);
                this.data.writeByte(Sereal.Tags.EXTEND);
                this.data.writeByte(nonAscii.test(vstring.value) ? 39 : 38);
                this.data.writeVarint(vstring.spelling.length);
                this.data.writeBytes(Sereal.Utils.stringToBytes(vstring.spelling));
            }
            else {
                var kind = Object.prototype.toString.call(value);
                if (kind === "[object Uint8Array]") {
                    if (value.length < 32)
                        this.data.writeByte(96 + value.length);
                    else {
                        this.data.writeByte(Sereal.Tags.BINARY);
                        this.data.writeVarint(value.length);
                    }
                    this.data.writeBytes(value);
                }
                else {
                    var array = Array.isArray(value);
                    if (!array && (kind !== "[object Object]" || !this.hasPlainPrototype(value)))
                        throw new Sereal.SerealException("unsupported JavaScript value");
                    this.writeAggregate(value, depth, array);
                }
            }
        }
        hasPlainPrototype(value) {
            var prototype = Object.getPrototypeOf(value);
            return prototype === null || prototype === Object.prototype || Object.getPrototypeOf(prototype) === null;
        }
        writeInteger(value) {
            if (value >= -16 && value <= 15) {
                this.data.writeByte(Number(value) & 31);
                return;
            }
            if (value >= 0) {
                this.data.writeByte(Sereal.Tags.VARINT);
            }
            else if (this.version >= 6) {
                this.data.writeByte(Sereal.Tags.NEG_VARINT);
                value = -value;
            }
            else {
                this.data.writeByte(Sereal.Tags.ZIGZAG);
                if (typeof value === "number" && value >= -4503599627370496)
                    value = -2 * value - 1;
                else {
                    if (typeof BigInt !== "function")
                        throw new Sereal.SerealException("large negative integers in protocol v1–v5 require BigInt");
                    value = -BigInt(value) * 2n - 1n;
                }
            }
            if (typeof value === "number")
                this.data.writeVarint(value);
            else
                this.data.writeBigVarint(value);
        }
        writeString(value) {
            if (textEncoder && typeof textEncoder.encodeInto === "function") {
                var length = utf8Length(value);
                this.data.writeByte(Sereal.Tags.STR_UTF8);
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
                }
                else {
                    bytes.push(utf8.charCodeAt(i));
                }
            }
            this.data.writeByte(Sereal.Tags.STR_UTF8);
            this.data.writeVarint(bytes.length);
            this.data.writeBytes(bytes);
        }
        writeKey(key) {
            var previous = this.keyOffsets.get(key);
            if (previous !== undefined) {
                this.data.writeByte(Sereal.Tags.COPY);
                this.data.writeVarint(previous);
                return;
            }
            var start = this.data.length;
            this.writeString(key);
            var offset = this.offsetAdjustment + start;
            if (1 + varintLength(offset) < this.data.length - start)
                this.keyOffsets.set(key, offset);
        }
        writeAggregate(value, depth, array) {
            var previous = this.tracked.get(value);
            if (previous !== undefined) {
                this.data.trackTag(previous);
                this.data.writeByte(Sereal.Tags.REFP);
                this.data.writeVarint(this.offsetAdjustment + previous);
                return;
            }
            this.data.writeByte(Sereal.Tags.REFN);
            this.tracked.set(value, this.data.length);
            if (array) {
                this.data.writeByte(Sereal.Tags.ARRAY);
                this.data.writeVarint(value.length);
                for (var i = 0; i < value.length; i++)
                    this.write(value[i], depth + 1);
            }
            else {
                var keys = Object.keys(value);
                if (this.keyOffsets == null)
                    this.keyOffsets = new Map();
                this.data.writeByte(Sereal.Tags.HASH);
                this.data.writeVarint(keys.length);
                for (var i = 0; i < keys.length; i++) {
                    this.writeKey(keys[i]);
                    this.write(value[keys[i]], depth + 1);
                }
            }
        }
    }
})(Sereal || (Sereal = {}));
Number.prototype.toHex = function () { return this.toString(16); };
Number.prototype.to8BitString = function () { return this.toString(2).padLeft(8, "0"); };
String.prototype.padLeft = function (totalWidth, paddingChar) {
    if (paddingChar == null || paddingChar == "")
        paddingChar = " ";
    var s = this;
    while (s.length < totalWidth)
        s = paddingChar + s;
    return s;
};
String.prototype.last = function (predicate) {
    if (this.length == 0)
        return null;
    if (predicate == null)
        return this[this.length - 1];
    for (var i = this.length; i >= 0; i--) {
        if (predicate(this[i]))
            return this[i];
    }
    return null;
};
var Sereal;
(function (Sereal) {
    /**
     * Snappy block format (https://github.com/google/snappy/blob/main/format_description.txt):
     * a varint holding the uncompressed length, then literal and copy elements.
     * Sereal frames a block itself, so this has no stream framing or checksums.
     */
    class Snappy {
        static decompress(input, limit = Sereal.Compression.DEFAULT_MAX_SIZE) {
            var pos = 0, length = 0, shift = 0, b;
            do {
                if (pos >= input.length || shift > 28)
                    throw new Sereal.SerealException("invalid Snappy length");
                b = input[pos++];
                length += (b & 127) * Math.pow(2, shift);
                shift += 7;
            } while (b >= 128);
            if (length > 0xffffffff || length > (input.length - pos) * Snappy.MAX_EXPANSION + 64)
                throw new Sereal.SerealException("Snappy length " + length + " is too large for " + input.length + " input bytes");
            Sereal.Compression.checkSize(length, limit);
            var output = new Uint8Array(length);
            var out = 0;
            while (pos < input.length) {
                var tag = input[pos++];
                var len, offset;
                switch (tag & 3) {
                    case 0:
                        len = tag >>> 2;
                        if (len >= 60) {
                            var extra = len - 59;
                            if (pos + extra > input.length)
                                throw new Sereal.SerealException("truncated Snappy literal length");
                            len = 0;
                            for (var i = 0; i < extra; i++)
                                len += input[pos + i] * Math.pow(2, 8 * i);
                            pos += extra;
                        }
                        len += 1;
                        if (len > input.length - pos || len > length - out)
                            throw new Sereal.SerealException("Snappy literal overruns its input or output");
                        output.set(input.subarray(pos, pos + len), out);
                        pos += len;
                        out += len;
                        continue;
                    case 1:
                        if (pos >= input.length)
                            throw new Sereal.SerealException("truncated Snappy copy");
                        len = 4 + ((tag >>> 2) & 7);
                        offset = ((tag >>> 5) << 8) | input[pos++];
                        break;
                    case 2:
                        if (pos + 2 > input.length)
                            throw new Sereal.SerealException("truncated Snappy copy");
                        len = (tag >>> 2) + 1;
                        offset = input[pos] | (input[pos + 1] << 8);
                        pos += 2;
                        break;
                    default:
                        if (pos + 4 > input.length)
                            throw new Sereal.SerealException("truncated Snappy copy");
                        len = (tag >>> 2) + 1;
                        offset = (input[pos] | (input[pos + 1] << 8) | (input[pos + 2] << 16)) + input[pos + 3] * 16777216;
                        pos += 4;
                }
                if (offset === 0 || offset > out || len > length - out)
                    throw new Sereal.SerealException("Snappy copy is out of range");
                // the source may overlap the bytes being written, so copy forwards one byte at a time
                for (var j = 0; j < len; j++, out++)
                    output[out] = output[out - offset];
            }
            if (out !== length)
                throw new Sereal.SerealException("Snappy block produced " + out + " of " + length + " bytes");
            return output;
        }
        static compress(input) {
            var output = [];
            Snappy.pushVarint(output, input.length);
            // independent 64 KiB blocks keep every offset within two bytes
            for (var start = 0; start < input.length; start += 65536)
                Snappy.compressBlock(input, start, Math.min(start + 65536, input.length), output);
            return new Uint8Array(output);
        }
        static compressBlock(input, start, end, output) {
            var HASH_BITS = 14;
            var table = new Int32Array(1 << HASH_BITS); // block-relative position + 1, 0 is empty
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
        static emitLiteral(input, from, to, output) {
            var n = to - from;
            if (n === 0)
                return;
            if (n <= 60) {
                output.push((n - 1) << 2);
            }
            else {
                var bytes = [];
                for (var v = n - 1; v > 0; v = Math.floor(v / 256))
                    bytes.push(v & 255);
                output.push((59 + bytes.length) << 2);
                for (var k = 0; k < bytes.length; k++)
                    output.push(bytes[k]);
            }
            for (var i = from; i < to; i++)
                output.push(input[i]);
        }
        static emitCopy(offset, len, output) {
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
        static emitCopy2(offset, len, output) {
            output.push(2 | ((len - 1) << 2), offset & 255, offset >>> 8);
        }
        static load32(input, i) {
            return (input[i] | (input[i + 1] << 8) | (input[i + 2] << 16) | (input[i + 3] << 24)) >>> 0;
        }
        /** 32-bit multiplication without Math.imul, which ES5 lacks */
        static mul32(a, b) {
            var lo = (a & 0xffff) * b;
            var hi = ((a >>> 16) * b) & 0xffff;
            return (lo + hi * 65536) >>> 0;
        }
        static pushVarint(output, value) {
            while (value >= 128) {
                output.push((value % 128) + 128);
                value = Math.floor(value / 128);
            }
            output.push(value);
        }
    }
    /** A block expands at most about 21 times (a 3 byte copy of 64 bytes); a
     *  larger declared length is refused before anything is allocated. */
    Snappy.MAX_EXPANSION = 32;
    Sereal.Snappy = Snappy;
})(Sereal || (Sereal = {}));
