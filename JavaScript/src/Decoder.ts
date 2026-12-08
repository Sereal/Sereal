"use strict";

namespace Sereal {

    export interface DecoderOptions {
        checksumKey?: Uint8Array;
        checksumPolicy?: string;
        requireChecksum?: boolean;
        maxUncompressedSize?: number;
        binaryAsUint8Array?: boolean;
        maxDepth?: number;
    }

    export class Decoder {

        private perlStyleObjects: boolean = false;
        private prefer_latin1: boolean = true;
        private log = console;
        private reader: DataReader;
        private tracked: Object;
        private objectType: string;
        private perlRefs = false;
        private preservePadding = false;
        private doc: SerealDocument;
        private debug: boolean = false;
        // Nesting of arrays and hashes, the containers Perl counts. Each
        // level may also hold a REFN and a WEAKEN, which recurse here too,
        // so maxFrames bounds the recursion itself. It protects the stack,
        // not the depth policy, so a lower maxDepth never lowers it.
        private maxDepth: number = 1000;
        private depth: number = 0;
        private maxFrames: number = 3 * 1000 + 16;
        private frames: number = 0;
        private version = 3;
        private offsetBase = 0;
        private valueStart = 0;
        private protectedPayload = false;
        private maxUncompressedSize = Compression.DEFAULT_MAX_SIZE;
        private binaryAsUint8Array = false;
        private checksumKey: Uint8Array;
        private checksumPolicy: Checksum.Policy;
        private minChecksumMode: number;
        private tagReaders: Array<(tag?: number, trackPos?: number) => any> = new Array(128);

        constructor(options: DecoderOptions = {}) {
            this.binaryAsUint8Array = !!options.binaryAsUint8Array;
            if (options.maxDepth != null) {
                var depth = options.maxDepth;
                if (Math.floor(depth) !== depth || depth < 1 || depth > 100000)
                    throw new SerealException("maxDepth must be an integer from 1 to 100000");
                this.maxDepth = depth;
                this.maxFrames = 3 * Math.max(depth, 1000) + 16;
            }
            if (options.maxUncompressedSize != null) {
                var limit = options.maxUncompressedSize;
                if (Math.floor(limit) !== limit || limit < 0 || limit > Consts.MAX_SAFE_INTEGER)
                    throw new SerealException("maxUncompressedSize must be a nonnegative safe integer");
                this.maxUncompressedSize = limit;
            }
            if (options.checksumKey != null) {
                Checksum.checkKey(options.checksumKey);
                this.checksumKey = new Uint8Array(options.checksumKey);
            }
            this.checksumPolicy = Checksum.parsePolicy(options.checksumPolicy);
            if (options.requireChecksum && (this.checksumPolicy === Checksum.Policy.Ignore ||
                                            this.checksumPolicy === Checksum.Policy.IgnoreWarn))
                throw new SerealException("requireChecksum conflicts with checksumPolicy ignore or ignore-warn");
            this.minChecksumMode = Math.max(Checksum.requiredMode(this.checksumPolicy), options.requireChecksum ? 1 : 0);
            if (options.requireChecksum && this.checksumKey == null)
                throw new SerealException("requireChecksum needs a checksumKey");
            if (this.minChecksumMode && this.checksumKey == null)
                throw new SerealException("checksumPolicy requires a checksumKey");
            this.mapTagReaders();
        }

        init(data: any) {
            this.tracked = {};
            // A previous document may have failed partway through decoding.
            this.depth = 0;
            this.frames = 0;
            this.version = 3;
            this.offsetBase = 0;
            this.valueStart = 0;
            this.protectedPayload = false;
            if (data instanceof DataReader)
                this.reader = <DataReader>data;
            else
                this.reader = new DataReader(data);
        }

        decodeDocument(data?: any) {
            try {
                return this._decodeDocument(data);
            } catch (e) {
                // report malformed input from DataView, RegExp etc. as our own exception
                if (e instanceof SerealException)
                    throw e;
                throw new SerealException(e && e.name ? e.name + ": " + e.message : String(e));
            }
        }

        private _decodeDocument(data?: any) {
            if (data != null) {
                this.init(data);
            }

            this.doc = new SerealDocument();
            var doc = this.doc;
            doc.header = new SerealDocumentHeader();


            var start = this.reader.pos;
            if (this.checksumKey != null) {
                // Authenticate and decode the same snapshot of caller-owned bytes.
                this.reader = new DataReader(new Uint8Array(this.reader.asUint8Array()));
                this.reader.pos = start;
            }
            doc.header.magic = this.reader.readInt32();
            var versionAndType = this.reader.readByte();

            this.version = doc.header.version = versionAndType & 15;
            doc.header.type = (versionAndType & ~15) >> 4;
            if (this.version < 1 || this.version > 7)
                throw new SerealException("unsupported protocol version " + this.version);
            if (doc.header.magic !== (this.version < 3 ? Consts.MAGIC_OLD : Consts.MAGIC))
                throw new SerealException("bad magic for protocol version " + this.version);
            this.protectedPayload = this.version >= 6 && doc.header.type >= 8 && doc.header.type <= 12;
            if (this.minChecksumMode && !this.protectedPayload)
                throw new SerealException("a keyed checksum is required");
            var type = this.protectedPayload ? doc.header.type - 8 : doc.header.type;

            doc.header.header_suffix_size = this.reader.readVarInt();
            var suffix: Uint8Array;
            if (doc.header.header_suffix_size > 0) {
                if (doc.header.header_suffix_size > this.reader.remaining())
                    throw new SerealException("header suffix extends past the end of the document");
                suffix = this.reader.readBytes(doc.header.header_suffix_size);
            }
            if (this.protectedPayload)
                doc.header.checksum_type = this.readChecksum(start);
            if (suffix != null && this.version >= 2) {
                doc.header.eight_bit_field = { value: suffix[0] };
                doc.header.eight_bit_field.has_user_metadata = (doc.header.eight_bit_field.value & 1) !== 0;
                if (doc.header.eight_bit_field.has_user_metadata)
                    doc.user_metadata = this.decodePayload(new DataReader(suffix.subarray(1)), false, 0);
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
                var inflated = type === 4 ? Compression.zstdDecompress(compressed, this.maxUncompressedSize)
                                          : Snappy.decompress(compressed, this.maxUncompressedSize);
                this.checkPayloadEnd(this.reader);
                doc.header.body_uncompressed_length = inflated.length;
                doc.body = this.decodeDocumentBody(inflated, headerLength);
            }
            else if (type === 0) {
                doc.body = this.decodeDocumentBody();
            }
            else {
                throw new SerealException("unsupported document type " + doc.header.type + " for protocol version " + this.version);
            }
            return doc;
        }

        private readChecksum(start: number): number {
            if (this.checksumPolicy === Checksum.Policy.Die && this.checksumKey == null)
                throw new SerealException("keyed checksum envelope requires a checksumKey");
            var type = this.reader.readByte();
            var length = this.reader.readVarInt();
            var expectedLength = Checksum.tagLength(type);
            if (expectedLength && length !== expectedLength)
                throw new SerealException("invalid checksum length");
            var tagStart = this.reader.pos;
            var tag = this.reader.readBytes(length);
            var tagEnd = this.reader.pos;
            if (this.reader.readVarInt() !== this.reader.remaining())
                throw new SerealException("checksummed payload length mismatch");

            if (this.checksumPolicy === Checksum.Policy.IgnoreWarn)
                this.log.warn("Ignoring Sereal checksum authentication by request");
            if (this.checksumPolicy === Checksum.Policy.Ignore || this.checksumPolicy === Checksum.Policy.IgnoreWarn)
                return type;
            if (!expectedLength || this.checksumKey == null) {
                if (!this.minChecksumMode && this.checksumPolicy === Checksum.Policy.VerifyIfAvailable) {
                    this.log.warn("Decoding checksummed Sereal document without authentication: no matching checksum key is configured");
                    return type;
                }
                throw new SerealException("unsupported checksum type " + type);
            }
            if (type + 1 < this.minChecksumMode)
                throw new SerealException("checksumPolicy requires checksum mode v" + this.minChecksumMode + " or higher");

            var bytes = this.reader.asUint8Array();
            var actual = Checksum.digest(this.checksumKey, type, bytes.subarray(start, tagStart), bytes.subarray(tagEnd));
            var difference = 0;
            for (var i = 0; i < length; i++)
                difference |= tag[i] ^ actual[i];
            if (difference)
                throw new SerealException("checksum verification failed");
            return type;
        }

        private checkPayloadEnd(reader: DataReader) {
            if (this.protectedPayload && reader.remaining())
                throw new SerealException("checksummed payload contains trailing bytes");
        }

        decodeDocumentBody(data?: Uint8Array, headerLength?: number): any {
            var offsetBase = this.version === 1 ? (data == null || headerLength == null ? this.reader.pos : headerLength) - 1 : 0;
            var body = data == null ? this.reader.toDataReader() : new DataReader(data);
            return this.decodePayload(body, true, offsetBase);
        }

        private decodePayload(body: DataReader, isBody: boolean, offsetBase: number): any {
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

        private readDeclaration() {
            if (this.reader.remaining() < 2)
                return;
            var start = this.reader.pos;
            if (this.reader.readByte() !== Tags.EXTEND || this.reader.readByte() !== 1) {
                this.reader.pos = start;
                return;
            }
            var payload = new DataReader(this.reader.readBytes(this.reader.readVarInt()));
            if (payload.readVarInt() !== 1 || payload.remaining() !== 2)
                throw new SerealException("invalid declaration kind or descriptor length");
            // opaque (127) and unknown layouts are rejected by default, as Perl and Go do;
            // known ones are accepted because no LONG_DOUBLE value is ever read
            var format = payload.readByte() & 127;
            if (format < 1 || format > 4 || payload.readByte() === 0)
                throw new SerealException("unsupported native LONG_DOUBLE descriptor (format " + format + ")");
        }

        private requireVersion(version: number, tag: string) {
            if (this.version < version)
                throw new SerealException(tag + " requires protocol version " + version);
        }

        read(): any {
            var byte = this.reader.readByte();
            // PAD only precedes a value: skip a run of them without recursing
            var pads = 0;
            while (byte === Tags.PAD) {
                pads++;
                byte = this.reader.readByte();
            }
            var tag = byte;

            var trackPos = null;
            if ((byte & Consts.TRACK_FLAG) != 0) {
                tag = byte & ~Consts.TRACK_FLAG;
                trackPos = this.reader.pos + this.offsetBase;
            }
            if (this.debug) this.log.debug("reading", { tag: tag, tagName: Tags[tag], absPos: this.reader.absPos, trackPos });

            var func = this.tagReaders[tag];
            if (func == null)
                throw new SerealException("Tag not supported: " + tag);
            var container = tag === Tags.ARRAY || tag === Tags.HASH
                || (tag >= Tags.ARRAYREF_0 && tag <= Tags.ARRAYREF_15)
                || (tag >= Tags.HASHREF_0 && tag <= Tags.HASHREF_15);
            if (container && ++this.depth > this.maxDepth)
                throw new SerealException("nesting deeper than " + this.maxDepth);
            if (++this.frames > this.maxFrames)
                throw new SerealException("nesting deeper than " + this.maxDepth);
            var out = func.call(this, tag, trackPos);
            this.frames--;
            if (container)
                this.depth--;

            if (trackPos != null)  // we double-track arrays ATM (but they just overwrite)
                this.track(trackPos, out);

            if (this.debug) this.log.debug("read", { tag: Tags[tag], value: out, pos: this.reader.pos, trackPos, });
            if (this.preservePadding)
                while (pads-- > 0)
                    out = new Padded(out);
            return out;
        }

        deflate(): Uint8Array {
            var arr = this.reader.readBytes(this.doc.header.body_compressed_length);
            return Compression.inflate(arr, this.doc.header.body_uncompressed_length, this.maxUncompressedSize);
        }

        read_weaken(): any {
            //this.log.debug("Weakening the next thing");
            // so the next thing HAS to be a ref (afaict) which means we can track it
            var value = this.read();
            var placeHolder = value instanceof PerlReference ? value : new PerlReference(value);
            var /*WeakReference<PerlReference>*/ wref = new WeakReference(placeHolder);
            return wref;
        }
        read_alias(): any {
            var alias = new Alias(this.read_tracked_item());
            return alias;
        }
        read_object_v(): PerlObject {
            var className: any = this.read_tracked_item();
            if (typeof className !== "string")
                throw new SerealException("invalid OBJECTV class name");
            return this.perlObject(className, this.read());
        }
        // Perl blesses every regexp into Regexp, which a RegExp already says.
        private perlObject(className: string, structure: any): any {
            if (className === "Regexp" && structure instanceof RegExp)
                return structure;
            return new PerlObject(className, structure);
        }
        read_refp(): any {
            var offset_prev = this.read_varint();
            var prv_value = this.getTracked(offset_prev);
            var prev = this.perlRefs ? new PerlReference(prv_value) : prv_value;
            return prev;
        }
        read_refn(): any {
            var out = this.read();
            if (this.perlRefs)
                out = new PerlReference(out);
            return out;
        }
        read_double(): number {
            var d = this.reader.readDouble();
            return d;
        }
        read_array(tag: number, trackPos: number): Object[] {
            var length = this.read_varint();
            return this._read_array(length, trackPos);
        }
        /**
         * if tag == 0, next is varint for number of elements, otherwise lower 4 bits are length
         *
         * @param tag lower 4 bits is length or 0 for next varint is length
         * @param track we might need to track since array elements could refer to us
         */
        read_array_ref(tag: number, trackPos: number): Object[] {
            var length = tag & 15;
            return this._read_array(length, trackPos);
        }

        _read_array(length: number, trackPos: number): Object[] {
            if (length > this.reader.remaining())
                throw new SerealException("array count exceeds remaining input");
            var arr = new Array(length);
            if (trackPos != null)
                this.track(trackPos, arr);

            for (var i = 0; i < length; i++) {
                arr[i] = this.read();
                if (this.debug) this.log.debug("Read array element ", i, arr[i]);
            }
            return arr;
        }

        read_binary(): any {
            var length = this.read_varint();
            return this.readBinaryBytes(length);
        }
        read_hash(tag: number, trackPos: number): Object {
            var num_keys = this.read_varint();
            return this._read_hash(num_keys, trackPos);
        }

        read_hash_ref(tag: number, trackPos: number): Object {
            var num_keys = tag & 15;
            return this._read_hash(num_keys, trackPos);
        }

        _read_hash(num_keys: number, trackPos: number): Object {
            if (num_keys > Math.floor(this.reader.remaining() / 2))
                throw new SerealException("hash count exceeds remaining input");
            var hash = {};
            if (trackPos != null)
                this.track(trackPos, hash);

            if (this.debug) this.log.debug("Reading ", num_keys, " hash elements");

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
        private readHashKey(): string {
            var reader = this.reader, bytes = reader.bytes, pos = reader.pos;
            if (pos < bytes.length && this.frames < this.maxFrames && !this.debug) {
                var tag = bytes[pos];
                if ((tag >= Consts.SHORT_BINARY_LOW && tag <= Consts.SHORT_BINARY_HIGH) || tag === Tags.STR_UTF8) {
                    reader.pos = pos + 1;
                    return this.readKeyString(tag);
                }
                if (tag === Tags.COPY) {
                    reader.pos = pos + 1;
                    var copyPos = this.copyPosition(pos);
                    var target = bytes[copyPos] & ~Consts.TRACK_FLAG;
                    if ((target >= Consts.SHORT_BINARY_LOW || target === Tags.STR_UTF8) &&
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
        private readKeyString(tag: number): string {
            var reader = this.reader, utf8 = tag === Tags.STR_UTF8;
            var length = utf8 ? reader.readVarInt() : tag & Consts.MASK_SHORT_BINARY_LEN;
            if (length > reader.remaining())
                reader.readBytes(length);  // throws
            var start = reader.pos;
            reader.pos = start + length;
            return Decoder.keyString(reader.bytes, start, length, utf8);
        }

        // Recently seen short keys, by their bytes. Handing V8 the same
        // string again lets it skip building and interning a new one.
        private static keyCache: Array<{ bytes: Uint8Array, utf8: boolean, key: string }> = new Array(4096);

        private static keyString(bytes: Uint8Array, start: number, length: number, utf8: boolean): string {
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

        private static makeKey(bytes: Uint8Array, start: number, length: number, utf8: boolean): string {
            if (utf8)
                return Decoder.decodeUTF8(bytes.subarray(start, start + length));
            if (length < 12) {
                var s = "";
                for (var i = 0; i < length; i++)
                    s += String.fromCharCode(bytes[start + i]);
                return s;
            }
            return Utils.bytesToString(bytes.subarray(start, start + length));
        }

        read_varint(): number {
            var x = this.reader.readVarInt();
            return x;
        }


        read_pos(tag: number): number {
            return tag;
        }

        read_neg(tag: number): number {
            return tag - 32;
        }

        read_pad(): any {
            var res = this.read();
            if (this.preservePadding)
                return new Padded(res);
            return res;
        }

        /** Read a short binary ISO-8859-1 (latin1) string, the lower bits of the tag hold the length */
        read_short_binary(tag: number): any {
            var length: number = tag & Consts.MASK_SHORT_BINARY_LEN;
            return this.readBinaryBytes(length);
        }

        private readBinaryBytes(length: number): any {
            return this.binaryAsUint8Array ? new Uint8Array(this.reader.readBytes(length)) : this.reader.readString(length);
        }

        private readText(role: string): string {
            var value = this.read();
            if (typeof value === "string")
                return value;
            if (value instanceof Uint8Array)
                return Utils.bytesToString(value);
            throw new SerealException(role + " is not a string");
        }
        read_UTF8(): string {
            var length = this.read_varint();
            return Decoder.decodeUTF8(this.reader.readBytes(length));
        }

        // Fatal TextDecoder accepts exactly the UTF-8 that decodeURIComponent
        // does; ignoreBOM keeps a leading U+FEFF in the string.
        private static utf8Decoder: TextDecoder = (function () {
            try {
                return typeof TextDecoder === "function" ? new TextDecoder("utf-8", { fatal: true, ignoreBOM: true }) : null;
            } catch (e) {
                return null;
            }
        })();

        private static decodeUTF8(bytes: Uint8Array): string {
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
                } catch (e) {
                    // fall through so malformed input fails as it always has
                }
            }
            var escaped = [];
            for (var i = 0; i < length; i++)
                escaped.push("%" + (bytes[i] + 256).toString(16).slice(1));
            return decodeURIComponent(escaped.join(""));
        }
        read_zigzag(): any {
            var n = this.reader.readInteger();
            if (typeof n === "number")
                return n % 2 ? -(n + 1) / 2 : n / 2;
            var value = (n >> BigInt(1)) ^ (-(n & BigInt(1)));
            var max = BigInt(Consts.MAX_SAFE_INTEGER);
            return value >= -max && value <= max ? Number(value) : value;
        }
        read_neg_varint(): any {
            this.requireVersion(6, "NEG_VARINT");
            var magnitude = this.reader.readInteger();
            if (magnitude === 0 || (typeof magnitude !== "number" && magnitude > (BigInt(1) << BigInt(63))))
                throw new SerealException("NEG_VARINT magnitude out of range");
            return -magnitude;
        }

        read_extend(): any {
            this.requireVersion(6, "EXTEND");
            var id = this.reader.readByte();
            if (id === 1)
                throw new SerealException("declaration is only allowed before the v7 body value");
            if (id === 255)
                return undefined;
            if (id !== 38 && id !== 39)
                throw new SerealException("unsupported extended tag " + id);
            var vstring = VString.parse(this.reader.readString(this.reader.readVarInt()));
            if ((id === 39) !== /[^\x00-\x7f]/.test(vstring.value))
                throw new SerealException("invalid v-string encoding");
            return vstring;
        }
        read_regex(): RegExp {
            var flags;
            var regex = this.readText("REGEXP pattern");

            // now read modifiers
            var tag = this.reader.readByte();
            if ((tag & Consts.SHORT_BINARY_LOW) == Consts.SHORT_BINARY_LOW) {
                var length: number = tag & Consts.MASK_SHORT_BINARY_LEN;
                flags = this.reader.readString(length);
            }
            else {
                throw new SerealException("Expecting SHORT_BINARY for modifiers of regexp, got: " + tag);
            }

            // i, m and s mean the same in Perl and JavaScript. JavaScript's \w
            // and \d are always ASCII, which is Perl's a; a pattern marked u or
            // l keeps those ASCII rules. Its \s matches Unicode spaces, so under
            // a it is narrowed to ASCII. n makes unnamed groups non-capturing.
            // d and p do not change what matches. JavaScript has nothing like x
            // or xx, so they are refused.
            if (!/^[imspadlun]*$/.test(flags))
                throw new SerealException("unsupported regular expression modifiers '" + flags + "'");
            var jsFlags = "";
            "ims".split("").forEach(function (f) { if (flags.indexOf(f) >= 0) jsFlags += f; });
            if (flags.indexOf("n") >= 0 || flags.indexOf("a") >= 0)
                regex = Decoder.rewritePerlPattern(regex, flags.indexOf("n") >= 0, flags.indexOf("a") >= 0);
            return new RegExp(regex, jsFlags);
        }

        // Rewrites a Perl pattern for JavaScript: with noCapture, unnamed
        // groups become (?:...) as under Perl's n; with asciiSpace, \s and \S
        // use Perl's ASCII space rules. Inside a class \s becomes the ASCII
        // list and \S is rejected because it cannot be substituted there.
        static rewritePerlPattern(pattern: string, noCapture: boolean, asciiSpace: boolean): string {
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
                            throw new SerealException("Perl /a with \\S inside a character class is unsupported");
                        out += "[^" + SPACES + "]";
                    } else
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
                    if (pattern.charAt(i) === "^") { out += "^"; i++; }
                    // Perl reads a leading ] as literal; JavaScript ends the class
                    if (pattern.charAt(i) === "]") { out += "\\]"; i++; }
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

        read_object(): Object {
            var position = this.reader.pos + this.offsetBase + 1;
            var className = this.readText("OBJECT class name");
            this.track(position, className);
            var structure = this.read();
            if (className === "Regexp" && structure instanceof RegExp)
                return structure;
            if (!this.perlStyleObjects && structure !== null && typeof structure === "object") {
                try {
                    return this.bless(this.getClassByName(className), structure);
                } catch (e) {
                    return new PerlObject(className, structure);
                }
            }
            return new PerlObject(className, structure);
        }

        read_tracked_item(): Object {
            var offset = this.read_varint();
            return this.getTracked(offset);
        }

        track(pos: number, val: Object) {
            if (this.debug) this.log.debug("track_stuff", "Saving ", val, " at offset ", pos);
            var ref = val; // autoboxing ftw
            var key = pos.toString();
            this.tracked[key] = ref;
        }

        getTracked(pos: number) {
            var key = pos.toString();
            if (!this.tracked.hasOwnProperty(key))
                throw new Error("tracked object not found");
            var val = this.tracked[pos];
            return val;
        }

        // Reads the offset after the COPY tag at tagPos and returns the
        // position of the earlier tag it names.
        private copyPosition(tagPos: number): number {
            var offset = this.read_varint();
            var copyPos = offset - this.offsetBase - 1;
            if (copyPos < this.valueStart || copyPos >= tagPos)
                throw new SerealException("COPY offset " + offset + " is not before the COPY tag");
            return copyPos;
        }

        read_copy(): any {
            var tagPos = this.reader.pos - 1;
            var copyPos = this.copyPosition(tagPos);
            var original = this.reader;
            var tag = original.view.getUint8(copyPos) & ~Consts.TRACK_FLAG;
            var readString: (tag: number) => any;
            if (tag >= Consts.SHORT_BINARY_LOW && tag <= Consts.SHORT_BINARY_HIGH)
                readString = this.read_short_binary;
            else if (tag === Tags.BINARY)
                readString = this.read_binary;
            else if (tag === Tags.STR_UTF8)
                readString = this.read_UTF8;
            else
                throw new SerealException("COPY target " + (copyPos + this.offsetBase + 1) + " is not a string");

            // A COPY reads only the earlier string, leaving tracking to the COPY tag itself.
            // When the string ends before the COPY tag, read it in place.
            var bytes = original.bytes;
            if (tagPos < bytes.length && Decoder.copyFits(bytes, copyPos + 1, tag, tagPos)) {
                var resume = original.pos;
                original.pos = copyPos + 1;
                try {
                    return readString.call(this, tag);
                } finally {
                    original.pos = resume;
                }
            }
            this.reader = new DataReader(original.asUint8Array().subarray(copyPos + 1, tagPos));
            try {
                return readString.call(this, tag);
            } finally {
                this.reader = original;
            }
        }


        // Whether the string body of a tag, starting at pos, with its length
        // varint for BINARY and STR_UTF8, ends at or before end.
        private static copyFits(bytes: Uint8Array, pos: number, tag: number, end: number): boolean {
            if (tag >= Consts.SHORT_BINARY_LOW)
                return pos + (tag & Consts.MASK_SHORT_BINARY_LEN) <= end;
            var length = 0, scale = 1;
            for (var i = 0; i < 8 && pos < end; i++, scale *= 128) {
                var byte = bytes[pos++];
                length += (byte & 127) * scale;
                if (byte < 128)
                    return pos + length <= end;
            }
            return false;
        }

        getClassByName(name: string): Function {
            throw new Error();
        }

        bless(ctor: Function, obj: Object): Object {
            throw new Error();
        }

        mapTagReaders() {
            this.tagReaders[Tags.POS_0] = this.read_pos;
            this.tagReaders[Tags.POS_1] = this.read_pos;
            this.tagReaders[Tags.POS_2] = this.read_pos;
            this.tagReaders[Tags.POS_3] = this.read_pos;
            this.tagReaders[Tags.POS_4] = this.read_pos;
            this.tagReaders[Tags.POS_5] = this.read_pos;
            this.tagReaders[Tags.POS_6] = this.read_pos;
            this.tagReaders[Tags.POS_7] = this.read_pos;
            this.tagReaders[Tags.POS_8] = this.read_pos;
            this.tagReaders[Tags.POS_9] = this.read_pos;
            this.tagReaders[Tags.POS_10] = this.read_pos;
            this.tagReaders[Tags.POS_11] = this.read_pos;
            this.tagReaders[Tags.POS_12] = this.read_pos;
            this.tagReaders[Tags.POS_13] = this.read_pos;
            this.tagReaders[Tags.POS_14] = this.read_pos;
            this.tagReaders[Tags.POS_15] = this.read_pos;
            this.tagReaders[Tags.NEG_16] = this.read_neg;
            this.tagReaders[Tags.NEG_15] = this.read_neg;
            this.tagReaders[Tags.NEG_14] = this.read_neg;
            this.tagReaders[Tags.NEG_13] = this.read_neg;
            this.tagReaders[Tags.NEG_12] = this.read_neg;
            this.tagReaders[Tags.NEG_11] = this.read_neg;
            this.tagReaders[Tags.NEG_10] = this.read_neg;
            this.tagReaders[Tags.NEG_9] = this.read_neg;
            this.tagReaders[Tags.NEG_8] = this.read_neg;
            this.tagReaders[Tags.NEG_7] = this.read_neg;
            this.tagReaders[Tags.NEG_6] = this.read_neg;
            this.tagReaders[Tags.NEG_5] = this.read_neg;
            this.tagReaders[Tags.NEG_4] = this.read_neg;
            this.tagReaders[Tags.NEG_3] = this.read_neg;
            this.tagReaders[Tags.NEG_2] = this.read_neg;
            this.tagReaders[Tags.NEG_1] = this.read_neg;

            this.tagReaders[Tags.VARINT] = () => this.reader.readInteger();
            this.tagReaders[Tags.ZIGZAG] = this.read_zigzag;
            this.tagReaders[Tags.NEG_VARINT] = this.read_neg_varint;
            this.tagReaders[Tags.EXTEND] = this.read_extend;
            this.tagReaders[Tags.DOUBLE] = this.read_double;
            this.tagReaders[Tags.FLOAT] = () => this.reader.readFloat();
            this.tagReaders[Tags.FLOAT_128] = () => {
                this.requireVersion(5, "FLOAT_128");
                return new Float128(new Uint8Array(this.reader.readBytes(16)));
            };
            this.tagReaders[Tags.LONG_DOUBLE] = () => { throw new SerealException("native LONG_DOUBLE is unsupported"); };

            this.tagReaders[Tags.TRUE] = () => true;
            this.tagReaders[Tags.FALSE] = () => false;
            this.tagReaders[Tags.YES] = () => { this.requireVersion(5, "YES"); return true; };
            this.tagReaders[Tags.NO] = () => { this.requireVersion(5, "NO"); return false; };
            this.tagReaders[Tags.UNDEF] = () => null;
            this.tagReaders[Tags.CANONICAL_UNDEF] = () => { this.requireVersion(3, "CANONICAL_UNDEF"); return undefined; };
            this.tagReaders[Tags.BINARY] = this.read_binary;
            this.tagReaders[Tags.STR_UTF8] = this.read_UTF8;

            this.tagReaders[Tags.REFN] = this.read_refn;
            this.tagReaders[Tags.REFP] = this.read_refp;

            this.tagReaders[Tags.OBJECT] = this.read_object;
            this.tagReaders[Tags.OBJECTV] = this.read_object_v;

            this.tagReaders[Tags.OBJECT_FREEZE] = this.read_object;  //TODO: properly support freeze objects - invoke 'thaw'
            this.tagReaders[Tags.OBJECTV_FREEZE] = this.read_object_v; //TODO: properly support freeze objects - invoke 'thaw'

            this.tagReaders[Tags.COPY] = this.read_copy;
            this.tagReaders[Tags.ALIAS] = this.read_alias;
            this.tagReaders[Tags.WEAKEN] = this.read_weaken;


            this.tagReaders[Tags.REGEXP] = this.read_regex;
            this.tagReaders[Tags.PAD] = this.read_pad;

            this.tagReaders[Tags.HASH] = this.read_hash;
            this.tagReaders[Tags.ARRAY] = this.read_array;

            this.tagReaders[Tags.ARRAYREF_0] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_1] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_2] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_3] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_4] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_5] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_6] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_7] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_8] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_9] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_10] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_11] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_12] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_13] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_14] = this.read_array_ref;
            this.tagReaders[Tags.ARRAYREF_15] = this.read_array_ref;

            this.tagReaders[Tags.HASHREF_0] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_1] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_2] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_3] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_4] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_5] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_6] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_7] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_8] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_9] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_10] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_11] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_12] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_13] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_14] = this.read_hash_ref;
            this.tagReaders[Tags.HASHREF_15] = this.read_hash_ref;

            this.tagReaders[Tags.SHORT_BINARY_0] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_1] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_2] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_3] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_4] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_5] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_6] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_7] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_8] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_9] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_10] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_11] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_12] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_13] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_14] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_15] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_16] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_17] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_18] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_19] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_20] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_21] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_22] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_23] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_24] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_25] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_26] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_27] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_28] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_29] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_30] = this.read_short_binary;
            this.tagReaders[Tags.SHORT_BINARY_31] = this.read_short_binary;


        }
    }


}
