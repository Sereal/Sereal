"use strict";

const assert = require("assert").strict;
const fs = require("fs");
const vm = require("vm");
const Sereal = require("../build/sereal.js");

const encoder = new Sereal.Encoder();
const decoder = new Sereal.Decoder();
const bundle = fs.readFileSync(require.resolve("../build/sereal.js"), "utf8");
const fallback = vm.runInNewContext(bundle + "\nSereal", {TextEncoder: undefined});
const fallbackEncoder = new fallback.Encoder();

for (const value of ["", "ascii\0text", "\u2028", "héλ世界", "💡".repeat(40),
                     "x".repeat(126) + "é", "x".repeat(16383) + "λ"]) {
    const bytes = encoder.encode(value);
    assert.equal(bytes.byteLength, bytes.buffer.byteLength);
    assert.equal(decoder.decodeDocument(bytes).body, value);
    assert.deepEqual(Buffer.from(bytes), Buffer.from(fallbackEncoder.encode(value)));
}
for (const value of ["\ud800", "\udc00", "x\ud800y"]) {
    assert.throws(() => encoder.encode(value), URIError);
    assert.throws(() => fallbackEncoder.encode(value), error => error.name === "URIError");
}

for (let version = 1; version <= 7; version++) {
    const versioned = new Sereal.Encoder(version);
    const values = [{"repeated-λ-key": 1}, {"repeated-λ-key": 2}];
    const packet = versioned.encode(values);
    assert.equal(packet[12], Sereal.Tags.STR_UTF8, "COPY points to the first string key");
    assert.deepEqual(Array.from(packet.slice(-3)), [Sereal.Tags.COPY, version === 1 ? 12 : 7, 2]);
    assert.equal(JSON.stringify(decoder.decodeDocument(packet).body), JSON.stringify(values));

    const shortKeys = versioned.encode(["x".repeat(256), {a: 1}, {a: 2}]);
    assert.deepEqual(Array.from(shortKeys.slice(-4)), [Sereal.Tags.STR_UTF8, 1, 97, 2],
                     "a COPY of equal size keeps the original key");

    const shared = [];
    shared.push(shared);
    const graph = [shared, "λ".repeat(2048), shared];
    const decoded = decoder.decodeDocument(versioned.encode(graph)).body;
    assert.equal(decoded[0], decoded[2], "REFP survives buffer growth");
    assert.equal(decoded[0], decoded[0][0], "the earlier referent retains its track flag");
}

const checksumKey = new Uint8Array(16).fill(5);
const signedDecoder = new Sereal.Decoder({checksumKey, requireChecksum: true});
const codecs = ["raw", "snappy", "zlib"];
if (typeof require("zlib").zstdCompressSync === "function") codecs.push("zstd");
for (const codec of codecs) {
    const signedEncoder = new Sereal.Encoder(7, codec, {checksumKey});
    const body = [{"lengthy key": "body"}, {"lengthy key": 2}];
    const metadata = [{"lengthy key": "metadata"}, {"lengthy key": 4}];
    const document = signedDecoder.decodeDocument(signedEncoder.encode(body, metadata));
    assert.equal(JSON.stringify(document.body), JSON.stringify(body));
    assert.equal(JSON.stringify(document.user_metadata), JSON.stringify(metadata));
}

console.log("Encoder UTF-8, COPY, growth and checksum checks passed");
