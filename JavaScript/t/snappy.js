// Snappy codec and Snappy-compressed documents; run with: node JavaScript/t/snappy.js
"use strict";
var fs = require("fs"), vm = require("vm"), path = require("path");

var root = path.join(__dirname, "..");
var ctx = { console: console };
vm.createContext(ctx);
vm.runInContext(fs.readFileSync(path.join(root, "libs/zlib-0.2.0/zlib.min.js"), "utf8"), ctx);
vm.runInContext("var Zlib = this.Zlib;" + fs.readFileSync(path.join(root, "build/sereal.js"), "utf8") + "\nthis.Sereal = Sereal;", ctx);
var Sereal = ctx.Sereal;
var U8 = vm.runInContext("Uint8Array", ctx);

var failed = 0, count = 0;
function ok(cond, name, extra) {
    count++;
    console.log((cond ? "ok " : "not ok ") + count + " - " + name + (cond || extra == null ? "" : " # " + extra));
    if (!cond) failed++;
}
function rejects(fn, re, name) {
    try {
        fn();
        ok(false, name, "no exception");
    } catch (e) {
        var isOwn = e instanceof Sereal.SerealException;
        ok(isOwn && re.test(e.msg), name, (e && e.constructor && e.constructor.name) + ": " + (isOwn ? e.msg : e.message));
    }
}
function hex(h) { return new U8(Buffer.from(h.replace(/ /g, ""), "hex")); }
function same(a, b) { return Buffer.compare(Buffer.from(a), Buffer.from(b)) === 0; }

// deterministic pseudo-random bytes
var seed = 12345;
function random() { seed = (seed * 1103515245 + 12345) % 2147483648; return seed / 2147483648; }

// inputs chosen to reach every element form: short and long literals (1 to 4
// length bytes), 1, 2 byte offset copies, overlapping copies, 64 KiB block edges
var inputs = {
    empty: new U8(0),
    one: hex("61"),
    "sixty literal": new U8(60).map(function (_, i) { return i * 7; }),
    "sixty-one literal": new U8(61).map(function (_, i) { return i * 7; }),
    "random 300": new U8(300).map(function () { return random() * 256; }),
    "random 70000": new U8(70000).map(function () { return random() * 256; }),
    "zero run 200000": new U8(200000),
    "short period": new U8(5000).map(function (_, i) { return "abcab".charCodeAt(i % 5); }),
    "far repeat": (function () {
        var a = new U8(140000), block = new U8(3000).map(function () { return random() * 256; });
        for (var i = 0; i < a.length; i++) a[i] = block[i % block.length] ^ (i % 40000 < 20 ? 1 : 0);
        return a;
    })(),
    "words": new U8(Buffer.from(new Array(3000).join("the quick brown fox ") + "jumps")),
};
Object.keys(inputs).forEach(function (name) {
    var input = inputs[name], packed = Sereal.Snappy.compress(input), unpacked;
    try { unpacked = Sereal.Snappy.decompress(packed); } catch (e) { unpacked = e.msg || e.message; }
    ok(unpacked instanceof U8 && same(unpacked, input), "Snappy round trip: " + name,
        typeof unpacked === "string" ? unpacked : unpacked.length + " bytes");
});
ok(Sereal.Snappy.compress(inputs["zero run 200000"]).length < 10000, "repetitive input compresses");

// blocks from the reference implementation (python-snappy) and hand-built ones
ok(same(Sereal.Snappy.decompress(hex("0a 0c61626364 0904")), Buffer.from("abcdabcdab")), "overlapping 1 byte offset copy");
ok(same(Sereal.Snappy.decompress(hex("06 0c61626364 060400")), Buffer.from("abcdab")), "2 byte offset copy");
ok(same(Sereal.Snappy.decompress(hex("06 0c61626364 0704000000")), Buffer.from("abcdab")), "4 byte offset copy");
ok(same(Sereal.Snappy.decompress(hex("03 f0 02 616263")), Buffer.from("abc")), "literal with a 1 byte length");

rejects(function () { Sereal.Snappy.decompress(hex("")); }, /length/, "empty block");
rejects(function () { Sereal.Snappy.decompress(hex("ffffffff7f 00")); }, /length/, "length wider than 32 bits");
rejects(function () { Sereal.Snappy.decompress(hex("ffffffff0f 0061")); }, /too large/, "declared length far beyond the input");
rejects(function () { Sereal.Snappy.decompress(hex("05 0c61626364")); }, /produced 4 of 5/, "short output");
rejects(function () { Sereal.Snappy.decompress(hex("03 0c61626364")); }, /overruns/, "literal past the declared length");
rejects(function () { Sereal.Snappy.decompress(hex("05 10 6162")); }, /overruns/, "literal past the input");
rejects(function () { Sereal.Snappy.decompress(hex("08 0c61626364 0100")); }, /out of range/, "copy offset zero");
rejects(function () { Sereal.Snappy.decompress(hex("08 0c61626364 0105")); }, /out of range/, "copy before the output");
rejects(function () { Sereal.Snappy.decompress(hex("05 0c61626364 0104")); }, /out of range/, "copy past the declared length");
rejects(function () { Sereal.Snappy.decompress(hex("08 0c61626364 0a04")); }, /truncated/, "truncated copy");
rejects(function () { Sereal.Snappy.decompress(hex("08 f8")); }, /truncated/, "truncated literal length");

// documents: type 2 in every protocol version, type 1 only in v1
var value = { list: new Array(200).join("x,").split(","), text: "λ", n: -67 };
value.again = value.list;
for (var v = 1; v <= 7; v++) {
    var wire = new Sereal.Encoder(v, "snappy").encode(value);
    var doc = new Sereal.Decoder().decodeDocument(wire);
    ok(doc.header.type === 2 && wire.length < new Sereal.Encoder(v).encode(value).length &&
        JSON.stringify(doc.body) === JSON.stringify(value) && doc.body.again === doc.body.list,
        "v" + v + " Snappy document round trip with shared array");
}
// type 1: header then a Snappy block running to the end of the document; the
// v1 COPY offset 7 is document-relative and must ignore the missing framing
var block = Buffer.from(Sereal.Snappy.compress(hex("426161 2f07"))).toString("hex");
ok(JSON.stringify(new Sereal.Decoder().decodeDocument(hex("3d73726c1100" + block)).body) === '["a","a"]',
    "v1 type 1 Snappy with a document offset");
rejects(function () { new Sereal.Decoder().decodeDocument(hex("3d73726c1200" + block)); }, /unsupported document type 1/,
    "type 1 Snappy is invalid after v1");
rejects(function () { new Sereal.Decoder().decodeDocument(hex("3df3726c2700 05" + block)); }, /exceeds remaining|too large|Snappy/,
    "type 2 length shorter than its block");

if (failed) process.exitCode = 1;
console.log(failed ? "# " + failed + " of " + count + " failed" : "# all " + count + " passed");
