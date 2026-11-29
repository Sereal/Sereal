# Experimental Kaitai description of Sereal

This is an experiment for [issue #158](https://github.com/Sereal/Sereal/issues/158),
using [Kaitai Struct](https://kaitai.io/) to inspect Sereal wire data. The
authoritative format description remains [sereal_spec.pod](../../sereal_spec.pod).
Nothing here participates in the Perl release or runtime build.

## What works

`sereal_packet.ksy` describes the packet envelope for protocols 1 through 7:
magic/version pairing, header suffixes and user data, checksum envelope lengths
and digest bytes, and compression framing. It exposes raw bodies and decompressed
zlib bodies as **flat wire-token sequences**. Each token records its byte offset,
track flag, tag, and immediate payload. Arrays/hashes record counts; references
and COPY record offsets. The inspection view includes v-string spellings,
declaration descriptors, portable v7 floats, and opaque binary128 bytes.

Open the `.ksy` and a packet in the [Kaitai Web IDE](https://ide.kaitai.io/) to
explore the generated tree beside the hex dump. There are no schema imports to
resolve. The tested execution target is Python; the IDE's JavaScript target has
the integer-precision limitation described below.

This is useful for examining framing, locating tags, inspecting a stored packet
without invoking THAW, and comparing wire representations across implementations.
It does not produce the decoded Perl object graph.

## Reproduce the experiment

Use Kaitai compiler **0.11**, Python 3, and runtime **kaitaistruct 0.11**. Obtain
the compiler from its [official release](https://github.com/kaitai-io/kaitai_struct_compiler/releases/tag/0.11).
The executable is `kaitai-struct-compiler` (`ksc` on some installations).

From the repository root:

```sh
python3 -m venv /tmp/sereal-kaitai-venv
/tmp/sereal-kaitai-venv/bin/pip install kaitaistruct==0.11
mkdir -p /tmp/sereal-kaitai-generated/python
kaitai-struct-compiler -t python \
    --outdir /tmp/sereal-kaitai-generated/python \
    experimental/kaitai/sereal_packet.ksy
export PYTHONPATH=/tmp/sereal-kaitai-generated/python

perl experimental/kaitai/generate_fixtures.pl /tmp/sereal-kaitai-fixtures
/tmp/sereal-kaitai-venv/bin/python experimental/kaitai/test_schema.py \
    /tmp/sereal-kaitai-fixtures
/tmp/sereal-kaitai-venv/bin/python experimental/kaitai/inspect_packet.py \
    /tmp/sereal-kaitai-fixtures/0031.srl
```

The fixture generator requires Perl 5.36 or later and built Encoder/Decoder
modules. Use the **same Perl that built the checkout's XS modules**, as with the
normal repository tests. It uses the shared corpus reader rather than extracting
the packed corpus independently. No fixtures or generated parsers need to be
checked in. Outputs belong outside the checkout.

The numbered fixture `0031.srl` is the generated raw v7 example; `0047.srl` has
header user data and `0050.srl` has a declaration. `manifest.json` identifies all
fixtures. Tests also cover malformed framing, truncated strings, overflowing and
unterminated varints, explicit rejection of native long doubles, and deliberately
demonstrate that token inspection does not enforce object-graph semantics.

## Measured results

Using Perl Encoder/Decoder **7.009** and Kaitai **0.11**, the Python parser read
and inspected **7,041 packets** with no failures: **6,990 stored raw packets**
from protocol v1-v6 round-trip corpora, and **51 examples** generated for this
experiment. The examples cover v1-v7 raw packets, incremental Snappy, zlib,
Zstandard, all three checksum algorithms with v6/v7 compression combinations,
header user data, v-strings, uint64 maximum, and a v7 declaration. Snappy and
Zstandard successes mean their **framing** was inspected, not decompression.

Compilation to Perl succeeds, but the generated Perl parser **does not work**.
Compiler 0.11 drops parameter arguments and initialization, including the
protocol version and varint accumulator state, and omits validation checks.
Running that output produced uninitialized-value warnings and incorrect lengths.
This was checked against the compiler's
[Perl backend source](https://github.com/kaitai-io/kaitai_struct_compiler/blob/0.11/shared/src/main/scala/io/kaitai/struct/languages/PerlCompiler.scala),
not just inferred from the errors. Do not use its output for this schema. Fixing
or replacing that backend is separate work; generated files have not been patched.

## Deliberate boundaries

- **Flat tokens:** children follow container tags in the stream. The schema does
  not enforce container arity, one root value, reference target validity, COPY
  semantics, object classes, declaration placement, or declaration uniqueness.
  A successful inspection is not proof that a Sereal decoder accepts the packet.
- **Checksum framing only:** digests are displayed, never authenticated. Header
  and payload inspection occurs without verification. This is unsuitable as an
  authenticated decoder or a gate for untrusted data.
- **Compression:** zlib is processed by Kaitai's built-in processor; Snappy and
  Zstandard stay opaque. Custom processors or external decompression would be
  needed to inspect those bodies. There is no decompression resource limit, so
  use trusted, reasonably sized packets for this experiment.
- **Native long double:** tag `0x24` is rejected explicitly. Legacy packets require
  producer ABI information; v7 requires tracking the applicable declaration.
  Declaration bytes are shown, but their state is not applied to later tokens.
- **Floating point:** v7 FLOAT and DOUBLE have little-endian numeric views.
  Legacy FLOAT/DOUBLE remain bytes because byte order is not declared in those
  packets. Binary128 remains 16 bytes, without a numeric conversion.
- **Offsets:** token positions are zero-based within their uncompressed body or
  header-data substream. They are not automatically converted to protocol v1's
  document-relative or later versions' one-based wire offsets.
- **Integers:** the Python target preserves all uint64 values. JavaScript uses
  `Number`, so the Web IDE cannot reliably represent integers above `2^53 - 1`.
  The JSON inspector renders varint values as decimal strings for this reason.

The bounded varint implementation uses the arithmetic-accumulation approach from
Kaitai's CC0
[`vlq_base128_le.ksy`](https://github.com/kaitai-io/kaitai_struct_formats/blob/master/common/vlq_base128_le.ksy),
kept inline so the schema can be opened independently.

The practical result is a useful independent envelope/token inspector and a
candidate visual aid alongside the prose specification. This experiment does
not establish that Kaitai can generate a complete Sereal implementation.
