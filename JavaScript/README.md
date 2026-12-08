# Sereal for JavaScript

Read and write portable Sereal documents in wire versions 1 through 7.
In Node.js, load the CommonJS module. In a browser, load
`build/sereal.js` as a script to get the same `Sereal` namespace.

```javascript
const Sereal = require("./build/sereal.js");
const bytes = new Sereal.Encoder().encode({ answer: 42 });
const document = new Sereal.Decoder().decodeDocument(bytes);
console.log(document.body.answer);  // 42
```

The bundle is compiled for ES2020. It needs Node.js 14 or later, or a
browser at least as new as Chrome 80, Edge 80, Firefox 74 or Safari 14.

Pass a second argument to `encode` to store header metadata in v2 and
later. The decoder returns it as `document.user_metadata`. Metadata and
the body each have their own reference offsets.

## Compression

`new Sereal.Encoder()` writes version 7 with raw framing. Pass the wire
version and compression name to choose another format.

| Compression | Wire versions | Node.js | Browser |
| --- | --- | --- | --- |
| `"raw"` | 1–7 | Built in | Built in |
| `"snappy"` | 1–7 | Built in | Built in |
| `"zlib"` | 3–7 | Native zlib | Load the bundled `libs/zlib-0.2.0/zlib.min.js` first |
| `"zstd"` | 4–7 | Requires native Zstd in `node:zlib` | Unsupported |

Both encoder and decoder support the combinations in the table. The
Snappy encoder uses incremental framing (type 2) in every version. The
decoder also accepts type 1 in v1 and in checksum envelopes. Zstd uses
a single frame with a declared content size. Node added its Zstd API in
versions 22.15.0 and 23.8.0. [Node.js zlib documentation](https://nodejs.org/api/zlib.html#zlibzstdcompresssyncbuffer-options)

The decoder limits the uncompressed size of a compressed body to 256 MiB
by default. Use `new Sereal.Decoder({maxUncompressedSize: bytes})` to
choose a limit in bytes. Zero rejects all nonempty compressed bodies.
Raw documents and header metadata are outside this limit.

The decoder also refuses arrays and hashes nested more than 1000 deep.
Only arrays and hashes count: a reference to an array is one level, and
padding and weak references add none. Use
`new Sereal.Decoder({maxDepth: n})` to change the limit. The JavaScript
stack bounds how deep a decoder can go in practice; Node reaches about
1400 levels of references to arrays, and a document that overflows the
stack fails with a SerealException.

## JavaScript and Perl values

The encoder accepts strings, `Uint8Array` (including Node buffers),
booleans, numbers and `null`. It uses `WeakMap` to preserve shared arrays,
plain objects and cycles. Use `BigInt` for integers outside the safe
`Number` range. Decoding those integers requires runtime `BigInt` support.
The encoder writes repeated hash keys as COPY tags when the reference is
shorter than writing the key again.

The decoder maps UTF-8 strings to JavaScript text. Binary strings decode
to Latin-1 text by default. To preserve the distinction through a read
and write, use `new Sereal.Decoder({binaryAsUint8Array: true})`. Binary
values then decode to independent byte arrays. Hash keys, class names and
regular expression patterns use JavaScript strings in both modes.

The decoder rejects native `LONG_DOUBLE` values and opaque `LONG_DOUBLE`
declarations. Floats use little-endian byte order in every version. This
excludes v1 to v6 documents from big-endian producers.

Perl regular expressions become plain `RegExp` objects using JavaScript's
matching rules. The decoder passes through `i`, `m` and `s` and rewrites
unnamed captures under Perl's `n` as `(?:...)`. For Perl's `a`, it narrows
`\s` to ASCII whitespace and adjusts `\S` to its complement. The decoder
rejects `\S` inside a character class, where it cannot preserve the
complement. JavaScript's `\w` and `\d` remain ASCII for Perl `u` and `l`
patterns, and JavaScript uses its own whitespace rules without `a`.

The decoder ignores `d` and `p`, and rejects `x` and `xx`. Perl-only
syntax, Unicode case folding and locale-sensitive matches can differ
between engines.

## Keyed checksums

Versions 6 and 7 support keyed checksums with every supported codec.
Pass a 16-byte `Uint8Array` key to both ends.

```javascript
const key = Sereal.Checksum.prepareKey(secretBytes, saltBytes);
const encoder = new Sereal.Encoder(7, "snappy", { checksumKey: key });
const decoder = new Sereal.Decoder({ checksumKey: key, requireChecksum: true });
const value = decoder.decodeDocument(encoder.encode("hello")).body;
```

The encoder defaults to wire checksum type 2. Set `checksumType` to
select type 0 or 1. The decoder defaults to `checksumPolicy: "die"` and
verifies protected documents before decompressing or interpreting their
contents. Pass `checksumPolicy` to the encoder or decoder. Hyphens and
underscores are interchangeable in policy names.

| Policy | Decoder behavior |
| --- | --- |
| `verify-if-available` | Verify if a matching key is available. Warn otherwise. |
| `die`, `allow_unsigned` | Verify protected packets and accept unsigned packets. |
| `require`, `require_key`, `require_v1` | Require a verified checksum of any supported type. |
| `require_v2`, `require_v3` | Require a verified checksum of Perl mode v2 or v3 respectively, or stronger. |
| `ignore`, `ignore-warn` | Skip verification. `ignore-warn` warns for each protected packet. |

A `require` policy makes the encoder require a key and a `checksumType`
that meets the minimum mode. Perl modes v1, v2 and v3 correspond to wire
types 0, 1 and 2. `requireChecksum: true` requires at least mode v1 and
conflicts with `ignore` and `ignore-warn`.

## Development

The checked-in `build/sereal.js` and `build/sereal.d.ts` are generated
from `src/` by TypeScript 5.9.3, the exact version `package.json` pins.
To regenerate them, run these commands in the `JavaScript` directory:

```sh
npm ci
npm run build
```

The build script runs `tsc -p .`, and the compiler options live in
`tsconfig.json`. Regenerating with the pinned compiler gives
byte-identical output.

Run `node t/malformed.js` and `node t/snappy.js` to test the bundle.
`t/perl_interop.js` checks both directions against Perl when
`SEREAL_PERL` names a Perl command that can load Sereal 7.011 or later.
Run it with a Zstd-capable Node to include that codec.
