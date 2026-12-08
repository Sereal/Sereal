// regression tests for malformed input; run with: node JavaScript/t/malformed.js
"use strict";
var fs = require("fs"), vm = require("vm"), path = require("path");

var root = path.join(__dirname, "..");
// A context has only the ECMAScript globals; pass in TextDecoder as Node and
// browsers provide it. Without it the decoder takes its fallback UTF-8 path.
function loadSereal(globals) {
    var ctx = Object.assign({ console: console }, globals);
    vm.createContext(ctx);
    vm.runInContext(fs.readFileSync(path.join(root, "libs/zlib-0.2.0/zlib.min.js"), "utf8"), ctx);
    vm.runInContext("var Zlib = this.Zlib;" + fs.readFileSync(path.join(root, "build/sereal.js"), "utf8") + "\nthis.Sereal = Sereal;", ctx);
    return ctx;
}
var ctx = loadSereal({ TextDecoder: TextDecoder });
var Sereal = ctx.Sereal;
var CtxUint8Array = vm.runInContext("Uint8Array", ctx);

// every packet starts with the v3 header: magic, version/type byte 0x03
// (protocol 3, raw body) and an empty header suffix (varint 0)
var HEADER = "3df3726c0300";

function decode(hexBody, header) {
    var bytes = new CtxUint8Array(Buffer.from((header == null ? HEADER : header) + hexBody, "hex"));
    return new Sereal.Decoder().decodeDocument(bytes).body;
}

var failed = 0, count = 0;
function ok(cond, name, extra) {
    count++;
    console.log((cond ? "ok " : "not ok ") + count + " - " + name + (cond || extra == null ? "" : " # " + extra));
    if (!cond) failed++;
}
function rejects(hexBody, re, name, header) {
    try {
        var res = decode(hexBody, header);
        ok(false, name, "decoded without error: " + String(JSON.stringify(res)).slice(0, 80));
    } catch (e) {
        var isOwn = e instanceof Sereal.SerealException;
        ok(isOwn && re.test(e.msg), name, (e && e.constructor && e.constructor.name) + ": " + (isOwn ? e.msg : e.message));
    }
}
function rejectsWith(fn, re, name) {
    try {
        fn();
        ok(false, name, "no exception");
    } catch (e) {
        var isOwn = e instanceof Sereal.SerealException;
        ok(isOwn && re.test(e.msg), name, (e && e.constructor && e.constructor.name) + ": " + (isOwn ? e.msg : e.message));
    }
}
function decodes(hexBody, expected, name, header) {
    try {
        var res = JSON.stringify(decode(hexBody, header));
        ok(res === JSON.stringify(expected), name, "got " + res);
    } catch (e) {
        ok(false, name, (e && e.constructor && e.constructor.name) + ": " + (e.msg || e.message));
    }
}
function repeat(s, n) { return new Array(n + 1).join(s); }

// ARRAYREF_2 [1, SHORT_BINARY_3 "abc"]
decodes("420163616263", [1, "abc"], "valid document");

// COPY to offset 1, which is the COPY tag itself: used to recurse until the stack overflowed
rejects("2f01", /COPY/, "copy referring to itself");
// COPY to offset 0, which is before the body
rejects("2f00", /COPY/, "copy offset zero");
// ARRAYREF_2 [COPY to offset 3, 1]: the target is after the COPY tag
rejects("422f0301", /COPY/, "copy referring forward");
// ARRAY of 19 arrays, each holding two COPYs of the previous one: doubles in size per level
rejects("2b1340422f032f03422f042f04422f092f09422f0e2f0e422f132f13422f182f18422f1d2f1d422f222f22422f272f27422f2c2f2c422f312f31422f362f36422f3b2f3b422f402f40422f452f45422f4a2f4a422f4f2f4f422f542f54",
    /COPY/, "copy of an item containing a copy");
// ARRAYREF_2 [SHORT_BINARY_1 "a", COPY to offset 2]
decodes("4261612f02", ["a", "a"], "valid copy");
// 100000 nested ARRAYREF_1 tags around the integer 1
rejects(repeat("41", 100000) + "01", /nesting/, "deep nesting");
decodes(repeat("41", 3) + "01", [[[1]]], "shallow nesting");

// HASHREF_1 {"__proto__": HASHREF_1 {"polluted": 1}}: used to replace the decoded object's prototype
(function () {
    var h = decode("51695f5f70726f746f5f5f5168706f6c6c7574656401");
    var CtxObject = vm.runInContext("Object", ctx);
    ok(Object.getPrototypeOf(h) === CtxObject.prototype, "__proto__ key leaves the prototype alone");
    ok(h.polluted === undefined, "__proto__ key does not add inherited properties");
    ok(Object.prototype.hasOwnProperty.call(h, "__proto__") && JSON.stringify(Object.keys(h)) === '["__proto__"]',
        "__proto__ key is an own enumerable property");
    ok(Object.getOwnPropertyDescriptor(h, "__proto__") && Object.getOwnPropertyDescriptor(h, "__proto__").value.polluted === 1,
        "__proto__ key keeps its value");
})();
// HASHREF_2 {"a": 1, "a": 2}: a repeated key keeps the last value
decodes("52616101616102", { a: 2 }, "repeated hash key");

// header suffix of 3 bytes with no user metadata (bit field 0x00) followed by
// two more suffix bytes and the body 1: the suffix bytes used to be read as the body
decodes("01", 1, "header suffix without metadata is skipped", "3df3726c0303000506");
decodes("01", 1, "v1 opaque header suffix is skipped", "3d73726c0105616c706861");
// header suffix of 3 bytes with user metadata 5, body 1
(function () {
    var doc = new Sereal.Decoder().decodeDocument(new CtxUint8Array(Buffer.from("3df3726c0303010500" + "01", "hex")));
    ok(doc.body === 1 && doc.user_metadata === 5, "header suffix with metadata", JSON.stringify([doc.body, doc.user_metadata]));
})();
// header suffix of 5 bytes with only two bytes left in the document
rejects("01", /suffix/, "header suffix past end", "3df3726c030500");
// bad magic
rejects("01", /magic/, "bad magic", "3df3726d0300");
// ARRAY with a count of 2^32-1 and no elements
rejects("2bffffffff0f", /./, "array count past end");
// STR_UTF8 of length 1000 with two bytes left
rejects("27e8076162", /./, "string length past end");
// REGEXP with pattern "(" and no flags
rejects("31612860", /./, "invalid regexp");

// ARRAYREF_3 ["a", COPY to offset 2, COPY to offset 4]: the second COPY targets the first.
var NESTED_COPY = "4361612f022f04";
// ARRAYREF_2 [SHORT_BINARY_1 "a", COPY to offset 2]
var VALID_COPY = "4261612f02";
(function () {
    var dec = new Sereal.Decoder();
    rejectsWith(function () { dec.decodeDocument(new CtxUint8Array(Buffer.from(HEADER + NESTED_COPY, "hex"))); },
        /COPY/, "reused decoder: decodeDocument rejects nested copy");
    var res;
    try { res = JSON.stringify(dec.decodeDocument(new CtxUint8Array(Buffer.from(HEADER + VALID_COPY, "hex"))).body); }
    catch (e) { res = "threw " + (e.msg || e.message); }
    ok(res === '["a","a"]', "reused decoder: decodeDocument then decodes a valid copy", res);

    // the same through init() and read(), which reuse this decoder's own state
    dec = new Sereal.Decoder();
    dec.init(new CtxUint8Array(Buffer.from(NESTED_COPY, "hex")));
    rejectsWith(function () { dec.read(); }, /COPY/, "reused decoder: read rejects nested copy");
    dec.init(new CtxUint8Array(Buffer.from(VALID_COPY, "hex")));
    try { res = JSON.stringify(dec.read()); } catch (e) { res = "threw " + (e.msg || e.message); }
    ok(res === '["a","a"]', "reused decoder: read then decodes a valid copy", res);

    // a document rejected for nesting must not count against the next one
    dec = new Sereal.Decoder();
    dec.init(new CtxUint8Array(Buffer.from(repeat("41", 1001) + "01", "hex")));
    rejectsWith(function () { dec.read(); }, /nesting/, "reused decoder: read rejects deep nesting");
    dec.init(new CtxUint8Array(Buffer.from(repeat("41", 999) + "01", "hex")));
    try { dec.read(); res = "ok"; } catch (e) { res = "threw " + (e.msg || e.message); }
    ok(res === "ok", "reused decoder: read then decodes 999 levels", res);
})();

var V7 = "3df3726c0700";
decodes("4261612f07", ["a", "a"], "v1 COPY uses a document offset", "3d73726c0100");
decodes("4261612f02", ["a", "a"], "v2 COPY uses a body offset", "3d73726c0200");
decodes("42a601612f02", ["a", "a"], "COPY accepts tracked BINARY", V7);
decodes("42a702cebb2f02", ["λ", "λ"], "COPY accepts tracked STR_UTF8", V7);
var aliasOfCopy = decode("43e161af022e04", V7);
ok(aliasOfCopy[2] instanceof Sereal.Alias && aliasOfCopy[2].obj === "a", "COPY can be tracked for ALIAS");
decodes("44220000003f350034", [0.5, true, 0, false], "v5 portable values", "3df3726c0500");
ok(decode("3cc300", V7) === -67, "v7 negative varint");
ok(decode("20ffffffffffffffffff01", V7) === BigInt("18446744073709551615"), "lossless 64-bit varint");
ok(decode("21ffffffffffffffffff01", V7) === BigInt("-9223372036854775808"), "lossless 64-bit zigzag");
ok(decode("2702cebb", V7) === "λ", "STR_UTF8 decodes UTF-8 rather than Latin-1");
ok(decode("38200102030405060708090a0b0c0d0e0f", V7) instanceof Sereal.Float128, "v7 preserves FLOAT_128 bytes");
ok(decode("3e26067636352e3636", V7).value === "AB", "v7 reads Perl v-strings");
decodes("3e01030102104261612f08", ["a", "a"], "v7 declaration preserves wire offsets", V7);
rejects("01", /version/, "future version rejected", "3df3726c0800");
rejects("3c00", /magnitude/, "zero NEG_VARINT rejected", V7);
rejects("3c43", /version/, "NEG_VARINT requires v6", "3df3726c0500");
rejects("01", /checksumKey/, "checksummed packets require a key", "3df3726c8700");

var key = new CtxUint8Array(16);
for (var index = 0; index < key.length; index++) key[index] = index;
ok(Buffer.from(Sereal.Checksum.digest(key, 0, new CtxUint8Array(0))).toString("hex") === "310e0edd47db6f72",
    "SipHash-2-4 reference vector");
var authenticated = new Sereal.Decoder({ checksumKey: key, requireChecksum: true });
var meta = {kind: "sample"};
meta.self = meta;
var metaDoc = authenticated.decodeDocument(new Sereal.Encoder(7, "zlib", {checksumKey: key}).encode(meta, meta));
ok(metaDoc.user_metadata.kind === "sample" && metaDoc.user_metadata.self === metaDoc.user_metadata &&
   metaDoc.body.self === metaDoc.body && metaDoc.body !== metaDoc.user_metadata,
   "authenticated metadata and body have independent reference graphs");
rejectsWith(function () { new Sereal.Encoder(1).encode(1, {}); }, /metadata requires protocol version 2/,
    "writer rejects structured metadata with v1");
var aliases = decode("42e1612e02", V7);
var copiedAliases = new Sereal.Decoder().decodeDocument(new Sereal.Encoder().encode(aliases)).body;
ok(aliases[1] instanceof Sereal.Alias && JSON.stringify(copiedAliases) === '["a","a"]',
   "writer maps a decoded scalar alias to its value");
rejectsWith(function () { authenticated.decodeDocument(new Sereal.Encoder().encode(1)); }, /required/,
    "required checksum rejects an unsigned packet");
for (var checksumType = 0; checksumType <= 2; checksumType++) {
    ["raw", "snappy", "zlib"].forEach(function (codec) {
        var wire = new Sereal.Encoder(7, codec, { checksumKey: key, checksumType: checksumType }).encode([1, -67, "λ"]);
        var document = authenticated.decodeDocument(wire);
        ok(document.header.checksum_type === checksumType && JSON.stringify(document.body) === '[1,-67,"λ"]',
            "verifies v7 " + codec + " checksum type " + checksumType);
        wire[wire.length - 1] ^= 1;
        rejectsWith(function () { authenticated.decodeDocument(wire); }, /verification failed/,
            "rejects a changed " + codec + " payload for checksum type " + checksumType);
    });
}
(function () {
    var plain = new Sereal.Encoder().encode(7);
    var signed = [0, 1, 2].map(function (type) {
        return new Sereal.Encoder(7, "raw", {checksumKey: key, checksumType: type}).encode(7);
    });
    var wrongKey = new CtxUint8Array(16);
    var words = {
        "die": 0, "allow_unsigned": 0, "allow-unsigned": 0,
        "require": 1, "require-key": 1, "require_key": 1, "require-v1": 1, "require_v1": 1,
        "require-v2": 2, "require_v2": 2, "require-v3": 3, "require_v3": 3
    };
    Object.keys(words).forEach(function (name) {
        var min = words[name];
        var decoder = new Sereal.Decoder({checksumKey: key, checksumPolicy: name});
        ok(decoder.decodeDocument(signed[2]).body === 7, name + " verifies mode v3");
        if (min) {
            rejectsWith(function () { decoder.decodeDocument(plain); }, /required/, name + " requires a signed packet");
            rejectsWith(function () { new Sereal.Encoder(7, "raw", {checksumPolicy: name}); }, /requires a checksumKey/,
                name + " requires a writer key");
        } else {
            ok(decoder.decodeDocument(plain).body === 7, name + " accepts unsigned packets");
        }
        if (min >= 2) {
            rejectsWith(function () { decoder.decodeDocument(signed[min - 2]); }, /requires checksum mode/,
                name + " rejects weaker checksums");
            rejectsWith(function () {
                new Sereal.Encoder(7, "raw", {checksumKey: key, checksumType: min - 2, checksumPolicy: name});
            }, /requires checksum mode/, name + " rejects weaker writer configuration");
        }
    });

    var warnings = [];
    ctx.console = { warn: function (message) { warnings.push(message); } };
    try {
        ["verify-if-available", "verify_if_available", "verify-if_available", "verify_if-available"].forEach(function (name) {
            var decoder = new Sereal.Decoder({checksumPolicy: name});
            var start = warnings.length;
            ok(decoder.decodeDocument(signed[1]).body === 7 && warnings.length === start + 1,
                name + " warns if the key is unavailable");
            rejectsWith(function () {
                new Sereal.Decoder({checksumKey: wrongKey, checksumPolicy: name}).decodeDocument(signed[1]);
            }, /verification failed/, name + " verifies when a key is available");
        });
        ["ignore", "ignore-warn", "ignore_warn"].forEach(function (name) {
            var decoder = new Sereal.Decoder({checksumKey: wrongKey, checksumPolicy: name});
            var start = warnings.length;
            ok(decoder.decodeDocument(signed[1]).body === 7 && warnings.length === start + (name === "ignore" ? 0 : 1),
                name + " skips authentication with the specified warning behavior");
            rejectsWith(function () {
                new Sereal.Decoder({checksumKey: key, checksumPolicy: name, requireChecksum: true});
            }, /conflicts/, name + " cannot override requireChecksum");
        });
    } finally {
        ctx.console = console;
    }
})();
rejects("3e0103017f1001", /LONG_DOUBLE/, "opaque LONG_DOUBLE declaration rejected", V7);
rejects("39", /CANONICAL_UNDEF requires protocol version 3/, "CANONICAL_UNDEF requires v3", "3d73726c0200");
decodes("423925", [undefined, null], "CANONICAL_UNDEF in v3", "3df3726c0300");
rejects("510102", /hash key/, "integer hash key rejected");
// REGEXP "a.c" with modifiers: i, m and s map directly, the rest are refused
(function () {
    var re = decode("3163612e636173");
    ok(re instanceof vm.runInContext("RegExp", ctx) && re.dotAll && re.source === "a.c", "REGEXP with the s modifier");
})();
ok(decode("3163612e636175").source === "a.c", "REGEXP charset modifier u keeps ASCII rules");
rejects("31636120626178", /modifiers 'x'/, "REGEXP x modifier has no JavaScript equivalent");
rejects("3163612e636167", /modifiers 'g'/, "REGEXP JavaScript-only flag rejected");
rejects("3163612e63627878", /modifiers 'xx'/, "REGEXP x modifier rejected");
rejects("5141616101", /hash key/, "array hash key rejected");

for (var protocol = 1; protocol <= 7; protocol++) {
    ["raw"].concat(protocol >= 3 ? ["zlib"] : []).forEach(function (codec) {
        var shared = ["λ", true, BigInt("18446744073709551615"), -67];
        var value = { left: shared, right: shared };
        value.self = value;
        var wire = new Sereal.Encoder(protocol, codec).encode(value);
        var document = new Sereal.Decoder().decodeDocument(wire);
        var actual = document.body;
        ok(document.header.version === protocol && actual.self === actual && actual.left === actual.right &&
            actual.left[0] === "λ" && actual.left[1] === true && actual.left[2] === shared[2] && actual.left[3] === -67,
            "v" + protocol + " " + codec + " round trip preserves integers, UTF-8 and reference identity");
    });
}

var typed = new Sereal.Decoder({binaryAsUint8Array: true});
var mixedBytes = new CtxUint8Array(Buffer.from(V7 + "51616b4361e92702c3a92f02", "hex"));
var mixed = typed.decodeDocument(mixedBytes).body.k;
ok(mixed[0] instanceof CtxUint8Array && mixed[0][0] === 233 && mixed[1] === "é" &&
    mixed[2] instanceof CtxUint8Array && mixed[2][0] === 107, "binary values retain bytes and binary keys remain property names");
mixedBytes.fill(0);
ok(mixed[0][0] === 233, "decoded binary values own their bytes");
var blob = new CtxUint8Array(64);
blob[63] = 255;
var binaryWire = new Sereal.Encoder().encode(blob);
ok(typed.decodeDocument(binaryWire).body[63] === 255 &&
    new Sereal.Decoder().decodeDocument(binaryWire).body.charCodeAt(63) === 255,
    "long binary values support typed bytes and the default Latin-1 mapping");
var typedRegex = typed.decodeDocument(new CtxUint8Array(Buffer.from(V7 + "3161616169", "hex"))).body;
ok(typedRegex.test("A"), "binary regexp patterns remain text");
var objects = typed.decodeDocument(new CtxUint8Array(Buffer.from(V7 + "422c6141402d0340", "hex"))).body;
ok(objects[0].name === "A" && objects[1].name === "A", "binary class names support OBJECT and OBJECTV");
rejectsWith(function () { new Sereal.Decoder({checksumKey: "0123456789abcdef"}); }, /16 bytes/,
    "a checksum key must be a byte array");
[-1, 0.5, Infinity, NaN].forEach(function (limit) {
    rejectsWith(function () { new Sereal.Decoder({maxUncompressedSize: limit}); }, /safe integer/,
        "invalid uncompressed size limit " + limit);
});

var native = require("../build/sereal.js");
var hasZstd = typeof require("zlib").zstdDecompressSync === "function";
function rejectsIn(port, fn, re, name) {
    try {
        fn();
        ok(false, name, "no exception");
    } catch (e) {
        ok(e instanceof port.SerealException && re.test(e.msg), name, e.msg || e.message);
    }
}
[[Sereal, "browser"], [native, "Node"]].forEach(function (env) {
    var port = env[0], platform = env[1];
    var codecs = ["snappy", "zlib"];
    if (platform === "Node" && hasZstd) codecs.push("zstd");
    codecs.forEach(function (codec) {
        var wire = new port.Encoder(7, codec).encode("bounded");
        ok(new port.Decoder({maxUncompressedSize: 9}).decodeDocument(wire).body === "bounded",
            platform + " " + codec + " accepts a body at the byte limit");
        rejectsIn(port, function () { new port.Decoder({maxUncompressedSize: 8}).decodeDocument(wire); },
            /maxUncompressedSize/, platform + " " + codec + " checks the output limit");
        if (codec === "zlib") {
            wire[6]--;
            rejectsIn(port, function () { new port.Decoder().decodeDocument(wire); }, /length|larger|buffer/i,
                platform + " zlib enforces the declared length during inflation");
            wire[6]++;
            wire[wire.length - 1] ^= 1;
            rejectsIn(port, function () { new port.Decoder().decodeDocument(wire); }, /check/,
                platform + " zlib validates the stream checksum");
        }
    });
});
rejectsWith(function () { new Sereal.Encoder(7, "zstd").encode(1); }, /native Zstd/,
    "browser reports missing native Zstd");
if (hasZstd) {
    [1, 1000, 150000].forEach(function (size) {
        var bytes = new Uint8Array(size);
        var packet = new native.Encoder(4, "zstd").encode(bytes);
        var doc = new native.Decoder({binaryAsUint8Array: true}).decodeDocument(packet);
        ok(doc.body.length === size && doc.header.type === 4 && doc.header.body_uncompressed_length >= size,
            "Zstd frame content size for " + size + " input bytes");
    });
    var zlib = require("zlib");
    var params = {};
    params[zlib.constants.ZSTD_c_contentSizeFlag] = 0;
    var sizeless = zlib.zstdCompressSync(Buffer.from([1]), {params: params});
    var sizelessDoc = Buffer.concat([Buffer.from([61, 243, 114, 108, 68, 0, sizeless.length]), sizeless]);
    rejectsIn(native, function () { new native.Decoder().decodeDocument(sizelessDoc); },
        /frame content size/, "Zstd requires a frame content size");
}
// Perl blesses every regexp into Regexp; it decodes to a plain RegExp.
function perlDoc(hex) { return new Sereal.Decoder().decodeDocument(Buffer.from(hex, "hex")).body; }
var perlRe = perlDoc("3df3726c03002c665265676578702831635e6124616d");  // qr/^a$/m
ok(Object.prototype.toString.call(perlRe) === "[object RegExp]" && perlRe.multiline && perlRe.source === "^a$", "Perl qr// decodes to a RegExp");
var otherClass = perlDoc("3df3726c03002c665265676578782831616160");   // bless qr/a/, "Regexx"
ok(otherClass instanceof Sereal.PerlObject && otherClass.name === "Regexx", "other classes keep PerlObject");
// Perl modifiers JavaScript has no flag for: u is accepted with ASCII rules,
// x has no equivalent and is refused.
var unicodeRe = perlDoc("3df3726c03002c6652656765787028312703e298ba6175");   // qr/\x{263a}/u
ok(Object.prototype.toString.call(unicodeRe) === "[object RegExp]" && unicodeRe.source === "\u263a" && unicodeRe.flags === "",
    "Perl u is accepted");
rejectsWith(function () { perlDoc("3df3726c03002c665265676578702831636120626178"); },
    /unsupported regular expression modifiers 'x'/, "Perl x is refused");
// Perl n makes unnamed groups non-capturing, so \1 is the named group:
// Perl matches "abb" and not "aba".
var noCapture = perlDoc("3df3726c03002c6652656765787028316e5e286129283f3c783e62295c3124616e");   // qr/^(a)(?<x>b)\1$/n
ok(noCapture.test("abb") && !noCapture.test("aba"), "Perl n counts groups as Perl does");
// Perl a keeps \s to ASCII spaces; JavaScript's \s also matches U+00A0.
var asciiSpace = perlDoc("3df3726c03002c665265676578702831645e5c73246161");   // qr/^\s$/a
ok(asciiSpace.test(" ") && asciiSpace.test("\u000b") && !asciiSpace.test("\u00a0"), "Perl a keeps \\s ASCII");
// qr/^[\S]$/a from Perl. The class would reject U+00A0 under JavaScript's rules.
rejectsWith(function () { perlDoc("3df3726c07002c665265676578702831665e5b5c535d246161"); },
    /inside a character class/, "Perl a rejects \\S inside a character class");
ok(Sereal.Decoder.rewritePerlPattern("[]a](b)", true, false) === "[\\]a](?:b)", "a leading ] stays literal in a class");

// Nesting: only arrays and hashes count against maxDepth, so Perl's long
// form REFN ARRAY costs one level, and PAD runs do not recurse at all.
function v3doc(body) { return new Uint8Array([61, 243, 114, 108, 3, 0].concat(body)); }
function nestedLong(n) {     // n arrays, each REFN ARRAY 1, around a 1
    var b = [];
    for (var i = 0; i < n; i++) b.push(0x28, 0x2b, 1);
    b.push(1);
    return v3doc(b);
}
function depthOf(v) { var d = 0; while (Array.isArray(v)) { v = v[0]; d++; } return d; }
ok(depthOf(new Sereal.Decoder().decodeDocument(nestedLong(1000)).body) === 1000,
    "1000 long-form arrays decode within the default depth");
rejectsWith(function () { new Sereal.Decoder().decodeDocument(nestedLong(1001)); }, /nesting deeper than 1000/,
    "1001 arrays exceed the default depth");
ok(depthOf(new Sereal.Decoder({maxDepth: 1200}).decodeDocument(nestedLong(1200)).body) === 1200,
    "maxDepth raises the limit");
rejectsWith(function () { new Sereal.Decoder({maxDepth: 10}).decodeDocument(nestedLong(11)); }, /nesting deeper than 10/,
    "maxDepth lowers the limit");
rejectsWith(function () { new Sereal.Decoder({maxDepth: 0}); }, /maxDepth/, "maxDepth must be positive");
var scalarRefs = [];                // 24 nested scalar references, no containers
for (var r = 0; r < 24; r++) scalarRefs.push(0x28);
scalarRefs.push(1);
ok(new Sereal.Decoder({maxDepth: 1}).decodeDocument(v3doc(scalarRefs)).body !== undefined,
    "a low maxDepth still allows scalar references, which are not containers");
(function () {
    var b = [];
    for (var i = 0; i < 100000; i++) b.push(0x3f);
    b.push(7);
    ok(new Sereal.Decoder().decodeDocument(v3doc(b)).body === 7, "a long PAD run does not recurse");
    var refs = [];
    for (var i = 0; i < 5000; i++) refs.push(0x28);
    refs.push(7);
    rejectsWith(function () { new Sereal.Decoder().decodeDocument(v3doc(refs)); }, /nesting deeper than/,
        "a long REFN chain is still bounded");
})();

// STR_UTF8 accepts exactly the well-formed UTF-8 of RFC 3629 and keeps a
// leading BOM, with and without TextDecoder.
[["TextDecoder", ctx], ["fallback", loadSereal({})]].forEach(function (pair) {
    var label = pair[0], S = pair[1].Sereal, U8 = vm.runInContext("Uint8Array", pair[1]);
    function str(hex) {
        var n = hex.length / 2, len = [];
        do { len.push((n & 127) | (n >= 128 ? 128 : 0)); n >>>= 7; } while (n);
        return "27" + Buffer.from(len).toString("hex") + hex;
    }
    function dec(body) { return new S.Decoder().decodeDocument(new U8(Buffer.from(HEADER + body, "hex"))).body; }
    function accepts(hex, expected, name) {
        var got;
        try { got = dec(str(hex)); } catch (e) { got = e; }
        ok(got === expected, label + " STR_UTF8 " + name, typeof got === "string" ? JSON.stringify(got) : String(got && got.msg));
    }
    function refuses(hex, name) {
        try {
            var got = dec(str(hex));
            ok(false, label + " STR_UTF8 refuses " + name, "decoded " + JSON.stringify(got));
        } catch (e) {
            ok(e instanceof S.SerealException && e.msg === "URIError: URI malformed", label + " STR_UTF8 refuses " + name,
                e && (e.msg || e.message));
        }
    }
    var ascii40 = repeat("61", 40);
    accepts("", "", "empty string");
    accepts("616263", "abc", "short ASCII");
    accepts(ascii40, repeat("a", 40), "long ASCII");
    accepts("00", "\u0000", "NUL");
    accepts("7f", "\u007f", "DEL");
    accepts(repeat("61", 7) + "cebb", "aaaaaaa\u03bb", "short ASCII then two-byte");
    accepts(ascii40 + "cebb", repeat("a", 40) + "\u03bb", "long ASCII then two-byte");
    accepts("c280", "\u0080", "lowest two-byte");
    accepts("dfbf", "\u07ff", "highest two-byte");
    accepts("e0a080", "\u0800", "lowest three-byte");
    accepts("ed9fbf", "\ud7ff", "below the surrogates");
    accepts("ee8080", "\ue000", "above the surrogates");
    accepts("efbfbf", "\uffff", "U+FFFF");
    accepts("efbbbf41", "\ufeffA", "leading BOM kept");
    accepts("41efbbbf", "A\ufeff", "BOM inside kept");
    accepts("f0908080", "\ud800\udc00", "lowest four-byte");
    accepts("f09f9880", "\ud83d\ude00", "emoji");
    accepts("f48fbfbf", "\udbff\udfff", "U+10FFFF");
    refuses("80", "lone continuation byte");
    refuses("61bf", "continuation byte after ASCII");
    refuses("c080", "overlong NUL");
    refuses("c1bf", "overlong two-byte");
    refuses("e08080", "overlong three-byte NUL");
    refuses("e09fbf", "overlong three-byte");
    refuses("f0808080", "overlong four-byte NUL");
    refuses("f08fbfbf", "overlong four-byte");
    refuses("eda080", "high surrogate");
    refuses("edbfbf", "low surrogate");
    refuses("eda0bdedb880", "CESU-8 surrogate pair");
    refuses("f4908080", "code point above U+10FFFF");
    refuses("f5808080", "lead byte F5");
    refuses("f888808080", "five-byte form");
    refuses("fe", "byte FE");
    refuses("ff", "byte FF");
    refuses("ce", "truncated two-byte");
    refuses("e4b8", "truncated three-byte");
    refuses("f09f98", "truncated four-byte");
    refuses(ascii40 + "ce", "long string truncated at the end");
    refuses("ce41", "two-byte with ASCII continuation");
    refuses("e4b841", "three-byte with ASCII continuation");
    refuses(repeat("61", 20) + "ff" + repeat("61", 20), "bad byte inside a long string");
    try {
        dec("51" + str("ff") + "01");
        ok(false, label + " STR_UTF8 hash key refuses bad UTF-8");
    } catch (e) {
        ok(e instanceof S.SerealException && e.msg === "URIError: URI malformed", label + " STR_UTF8 hash key refuses bad UTF-8",
            e && (e.msg || e.message));
    }
    var h = dec("52" + str("cebb") + "01" + str("616263") + "02");
    ok(JSON.stringify(h) === '{"\u03bb":1,"abc":2}', label + " STR_UTF8 hash keys", JSON.stringify(h));
});

// Hash keys become own enumerable, writable, configurable data properties,
// even where Object.prototype has a property, a setter or is frozen.
(function () {
    function sb(text) { return (0x60 + text.length).toString(16) + Buffer.from(text).toString("hex"); }
    function hashHex(pairs) {
        return (0x50 + pairs.length).toString(16) + pairs.map(function (p) { return sb(p[0]) + "0" + p[1]; }).join("");
    }
    function check(S, U8, label, pairs, expected) {
        var h = new S.Decoder().decodeDocument(new U8(Buffer.from(HEADER + hashHex(pairs), "hex"))).body;
        var keys = Object.keys(expected);
        var good = JSON.stringify(Object.getOwnPropertyNames(h)) === JSON.stringify(keys) && keys.every(function (k) {
            var d = Object.getOwnPropertyDescriptor(h, k);
            return d && d.value === expected[k] && d.enumerable && d.writable && d.configurable && !d.get && !d.set;
        });
        ok(good, label, JSON.stringify(Object.getOwnPropertyNames(h)));
        return h;
    }
    var U8 = vm.runInContext("Uint8Array", ctx);
    var h = check(Sereal, U8, "hash keys named after Object.prototype members are own properties",
        [["toString", 1], ["constructor", 2], ["hasOwnProperty", 3], ["valueOf", 4], ["x", 5]],
        { toString: 1, constructor: 2, hasOwnProperty: 3, valueOf: 4, x: 5 });
    ok(Object.getPrototypeOf(h) === vm.runInContext("Object.prototype", ctx), "shadowing keys keep the prototype");
    check(Sereal, U8, "integer-like hash keys come first, as for plain objects",
        [["b", 1], ["1", 2], ["a", 3]], { "1": 2, b: 1, a: 3 });
    check(Sereal, U8, "a repeated __proto__ key keeps the last value",
        [["__proto__", 1], ["__proto__", 2]], { ["__proto__"]: 2 });
    check(Sereal, U8, "a repeated inherited key keeps the last value",
        [["toString", 1], ["toString", 2]], { toString: 2 });

    var trapped = loadSereal({ TextDecoder: TextDecoder });
    vm.runInContext("var setterCalls = 0; Object.defineProperty(Object.prototype, 'trap', " +
        "{ set: function (v) { setterCalls++; }, get: function () { return 'inherited'; }, configurable: true });", trapped);
    check(trapped.Sereal, vm.runInContext("Uint8Array", trapped), "a setter on Object.prototype is not called",
        [["trap", 1], ["other", 2]], { trap: 1, other: 2 });
    ok(vm.runInContext("setterCalls", trapped) === 0, "Object.prototype setter saw no hash key");

    var frozen = loadSereal({ TextDecoder: TextDecoder });
    vm.runInContext("Object.freeze(Object.prototype);", frozen);
    check(frozen.Sereal, vm.runInContext("Uint8Array", frozen), "a frozen Object.prototype does not block shadowing keys",
        [["toString", 1], ["__proto__", 2], ["y", 3]], { toString: 1, ["__proto__"]: 2, y: 3 });
})();

// Varints, short and long strings, and reads past the end of the input.
(function () {
    var OOB = /^RangeError: Offset is outside the bounds of the DataView$/;
    rejects("", OOB, "empty body reads past the end");
    rejects("20", OOB, "VARINT without bytes reads past the end");
    rejects("20ff", OOB, "truncated VARINT reads past the end");
    rejects("2080", OOB, "VARINT with a continuation at the end reads past the end");
    rejects("26", OOB, "BINARY without a length reads past the end");
    rejects("65616263", /^byte length exceeds remaining input$/, "SHORT_BINARY past the end");
    rejects("2605616263", /^byte length exceeds remaining input$/, "short BINARY past the end");
    rejects("260d" + repeat("61", 12), /^byte length exceeds remaining input$/, "long BINARY past the end");
    rejects("20ffffffffffffffffff02", /^varint exceeds 64 bits$/, "VARINT over 64 bits");
    rejects("20ffffffffffffffffffff01", /^varint exceeds 64 bits$/, "VARINT over ten bytes");
    rejects("26ffffffffffffff7f", /safe integer range/, "BINARY length beyond the safe integer range");
    [["2000", 0], ["207f", 127], ["208001", 128], ["20ff7f", 16383], ["20808001", 16384],
     ["20ffffffff0f", 4294967295], ["20ffffffffffffff0f", 9007199254740991]].forEach(function (c) {
        ok(decode(c[0]) === c[1], "VARINT " + c[1]);
    });
    ok(decode("2080808080808080808001") === BigInt("9223372036854775808"), "VARINT 2^63 is a BigInt");
    ok(decode("20" + repeat("80", 7) + "10") === BigInt("9007199254740992"), "VARINT 2^53 is a BigInt");
    decodes("6a" + Buffer.from("abcdefghij").toString("hex"), "abcdefghij", "SHORT_BINARY of 10 bytes");
    decodes("6b" + Buffer.from("abcdefghijk").toString("hex"), "abcdefghijk", "SHORT_BINARY of 11 bytes");
    decodes("6c" + Buffer.from("abcdefghijkl").toString("hex"), "abcdefghijkl", "SHORT_BINARY of 12 bytes");
    decodes("63e9ff00", "éÿ\u0000", "SHORT_BINARY is Latin-1");
    decodes("2614" + repeat("e9", 20), repeat("é", 20), "long BINARY is Latin-1");
    decodes("42" + "6161" + "20ff01", ["a", 255], "values after a short string");
})();

// COPY reads only bytes before its own tag, wherever the target points.
decodes("4264616261782f04", ["abax", "ax"], "COPY into an earlier string that ends before the COPY");
decodes("4267616261260263782f06", ["aba&\u0002cx", "cx"], "COPY of an embedded BINARY that fits");
decodes("42662702cebb61612f03", ["'\u0002\u00ce\u00bbaa", "\u03bb"], "COPY of an embedded STR_UTF8 that fits");
rejects("426261652f04", /^byte length exceeds remaining input$/, "COPY whose SHORT_BINARY runs past the COPY tag");
rejects("42636126052f04", /^byte length exceeds remaining input$/, "COPY whose BINARY runs past the COPY tag");
rejects("426261262f04", /^RangeError: Offset is outside the bounds of the DataView$/, "COPY whose BINARY length is the COPY tag");
rejects("4264612680802f04", /^RangeError: Offset is outside the bounds of the DataView$/, "COPY whose BINARY length runs into the COPY tag");
rejects("42642702ce412f03", /^URIError: URI malformed$/, "COPY of malformed STR_UTF8");

// Hash keys: SHORT_BINARY, STR_UTF8, COPY of either, and everything that
// takes the general path, including the limits that path enforces.
(function () {
    function sb(text) { return (0x60 + text.length).toString(16) + Buffer.from(text, "latin1").toString("hex"); }
    function u8(text) { var b = Buffer.from(text, "utf8"); return "27" + (b.length < 128 ? ("0" + b.length.toString(16)).slice(-2) : "") + b.toString("hex"); }
    decodes("52" + sb("") + "01" + sb("a") + "02", { "": 1, a: 2 }, "empty and one-byte keys");
    var k16 = "abcdefghijklmnop", k17 = k16 + "q";
    decodes("52" + sb(k16) + "01" + sb(k17) + "02", { abcdefghijklmnop: 1, abcdefghijklmnopq: 2 }, "16- and 17-byte keys");
    // the same two bytes as a Latin-1 and as a UTF-8 key, twice over
    var both = "54" + sb("Ã©") + "01" + u8("é") + "02" + sb("Ã©") + "03" + u8("é") + "04";
    decodes(both, { "Ã©": 3, "é": 4 }, "Latin-1 and UTF-8 keys with the same bytes stay apart");
    decodes(both, { "Ã©": 3, "é": 4 }, "Latin-1 and UTF-8 keys with the same bytes stay apart again");
    var many = [], expected = {};
    for (var i = 0; i < 6000; i++) { many.push(sb("k" + i) + "01"); expected["k" + i] = 1; }
    var big = decode("2af02e" + many.join(""));  // HASH with a count of 6000
    ok(JSON.stringify(big) === JSON.stringify(expected), "6000 distinct keys", Object.keys(big || {}).length);
    // HASHREF_2 {"name": 1, COPY "name" ...}: Perl repeats keys as COPY
    decodes("42" + "51" + sb("name") + "01" + "51" + "2f03" + "02", [{ name: 1 }, { name: 2 }], "COPY of a SHORT_BINARY key");
    decodes("42" + "51" + u8("λ") + "01" + "51" + "2f03" + "02", [{ "λ": 1 }, { "λ": 2 }], "COPY of a STR_UTF8 key");
    decodes("42" + "26026b6b" + "51" + "2f02" + "01", ["kk", { kk: 1 }], "COPY of a BINARY key");
    decodes("42" + "e26b6b" + "51" + "2f02" + "01", ["kk", { kk: 1 }], "COPY of a tracked key");
    rejects("42" + "01" + "51" + "2f02" + "01", /^COPY target 2 is not a string$/, "COPY key of a number");
    rejects("51" + "2f05" + "01", /^COPY offset 5 is not before the COPY tag$/, "COPY key forward");
    rejects("42" + "6265" + "51" + "2f03" + "01", /^byte length exceeds remaining input$/, "COPY key running past its tag");
    rejects("42" + "632702ce41" + "51" + "2f03" + "01", /^URIError: URI malformed$/, "COPY key of malformed UTF-8");
    rejects("51" + "65616263", /^byte length exceeds remaining input$/, "SHORT_BINARY key past the end");
    rejects("51" + "2705616263", /^byte length exceeds remaining input$/, "STR_UTF8 key past the end");
    rejects("52" + sb("a") + "01" + "27", /^RangeError: Offset is outside the bounds of the DataView$/, "STR_UTF8 key without a length");
    rejects("52" + sb("abc") + "01", /^RangeError: Offset is outside the bounds of the DataView$/, "hash without its second key");
    rejects("51" + "01" + "01", /^hash key is not a string$/, "number as a hash key");
    decodes("51" + "3f" + sb("p") + "01", { p: 1 }, "PAD before a key");
    var tracked = decode("42" + "51" + "e26b6b" + "01" + "2e03");
    ok(tracked && tracked[1] instanceof Sereal.Alias && tracked[1].obj === "kk", "tracked key can be aliased");
    var bin = new Sereal.Decoder({ binaryAsUint8Array: true }).decodeDocument(new CtxUint8Array(Buffer.from(HEADER +
        "52" + sb("ab") + "01" + "2602cdef" + "02", "hex"))).body;
    ok(JSON.stringify(Object.keys(bin)) === '["ab","Íï"]', "binaryAsUint8Array keys stay strings", JSON.stringify(bin));
    // frames: n REFNs, then the hash, its key and its value
    function refsToHash(n, rest) { return repeat("28", n) + "51" + rest; }
    ok(JSON.stringify(decode(refsToHash(3014, sb("k") + "01"))) === '{"k":1}', "key at the frame limit");
    rejects(refsToHash(3015, sb("k") + "01"), /^nesting deeper than 1000$/, "key past the frame limit");
    rejects(refsToHash(3015, sb("k")), /^nesting deeper than 1000$/, "key past the frame limit before a missing value");
    rejects(refsToHash(3015, "2f01"), /^nesting deeper than 1000$/, "COPY key past the frame limit");
})();

(function () {
    var View = vm.runInContext("DataView", ctx);
    var reader = new Sereal.DataReader(CtxUint8Array.of(17, 18, 19, 20));
    var replacement = CtxUint8Array.of(0, 23, 24, 65, 66);
    reader.view = new View(replacement.buffer, 1, 4);
    ok(reader.readByte() === 23 && reader.readInteger() === 24 && reader.readString(2) === "AB",
        "DataReader uses the replacement view for all byte reads");

    var BufferClass = vm.runInContext("ArrayBuffer", ctx);
    var buffer = new BufferClass(1, { maxByteLength: 4 });
    if (typeof buffer.resize === "function") {
        reader = new Sereal.DataReader(new View(buffer));
        buffer.resize(3);
        new CtxUint8Array(buffer).set([65, 66, 67]);
        ok(reader.readString(2) === "AB" && reader.readInteger() === 67,
            "DataReader follows a length-tracking view after the buffer grows");
        buffer.resize(1);
        reader.pos = 0;
        ok(reader.readByte() === 65 && reader.remaining() === 0,
            "DataReader follows a length-tracking view after the buffer shrinks");
    }
})();
if (failed) process.exitCode = 1;
console.log(failed ? "# " + failed + " of " + count + " failed" : "# all " + count + " passed");
