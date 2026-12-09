Sereal implementation in Java
=============================

Java 17 or later is required.

Release versions
----------------

The Java artifacts share a Maven version in the form `PROTOCOL.RELEASE.DEV`.

- `PROTOCOL` is the highest Sereal wire version the Java codecs can read and write.
- `RELEASE` is the Perl module release it matches, read as a dotted version:
  Perl `7.011` is Java `7.11.0`.
- `DEV` is `0` for a stable release and starts at `1` for development builds
  within a release series. Maven snapshots use the `-SNAPSHOT` suffix.

`7.0.0` was the first stable release with v7 support. From `7.11.0` every
Sereal implementation shares the Perl release number. `7.11.1-SNAPSHOT` is an
example development build after it. To choose the wire version written by an
encoder, use `EncoderOptions.protocolVersion(...)`. Fresh encoder options
default to wire version 4.

Perl uses its major module version for the highest Sereal wire protocol it
supports. The digits after the decimal identify a module release in that
protocol series. In Perl Sereal `7.009`, `7` means protocol v7 and `009`
identifies that release of the modules. Bug fixes, performance improvements,
and documentation updates can ship in the same protocol series.

Java `7.0.0` used Perl `Sereal::Encoder` and `Sereal::Decoder`, both at
`7.009`, as its compatibility baseline. Java `7.11.0` matches `7.011`.

Hack
----

Run the basic Java test suite

    $ mvn test

or

    $ make test

Run the full compatibility test suite (builds and uses the Perl Sereal
implementation)

    $ make compat CORPUS_PROTO_VER=7 CORPUS_COMPRESS=SRL_ZSTD

The compatibility suite needs the Perl module Test::LongString (imported by
Sereal::TestSet).

Run the benchmarks:

    $ mvn -P benchmarks clean package
    # use java -jar benchmarks/target/benchmarks.jar -h for detailed usage
    $ java -jar benchmarks/target/benchmarks.jar

Protocol v7 and checksums
-------------------------

The decoders (`Decoder`, `TokenDecoder` and the Jackson `SerealParser`)
accept protocol versions 1 to 7. The encoders default to protocol version 4.
Set `EncoderOptions.protocolVersion(7)` to write v7 packets with portable
little-endian floats. The decoders reject native `LONG_DOUBLE` values.

New values:

* `PerlVString` (EXTEND VSTRING, v6): a Perl v-string such as `v1.2.3`,
  carried as its spelling. `TokenDecoder` returns the `VSTRING` token and
  `TokenEncoder.appendVString()` writes one; jackson parses it as a string.
* `Float128` (FLOAT_128, v5): the 16 raw bytes of an IEEE binary128 float.
  Supply little-endian bytes when encoding v7.
  `TokenDecoder` returns the `FLOAT128` token; jackson exposes it as an
  embedded object.
* YES/NO (v5) decode as `true`/`false`; NEG_VARINT (v6) decodes as a `Long`.
  Starting with protocol version 6, encoders write integers below -16 as NEG_VARINT.

Starting with protocol version 2, `Decoder` reads `OBJECT_FREEZE` and
`OBJECTV_FREEZE` as data. By default, `PerlObject.getName()` returns the
class name and `getData()` returns the array of arguments produced by
Perl's `FREEZE`. The argument list can use either a compact `ARRAYREF`
or `REFN` followed by `ARRAY`. The usual object options and custom
type mapper apply.
Java does not call `THAW`. `TokenDecoder` exposes the class name on
`OBJECT_START` followed by the argument array and `OBJECT_END`. Jackson
exposes the argument array, as it does for an ordinary array-backed object.

`Decoder` and Jackson compile regular expressions using Java's `Pattern`
rules. They map Perl's `i`, `m`, `s` and `x` to Java flags, treat `xx`
as `x`, and ignore `p`. Other modifiers and syntax the Java engine
cannot compile cause an error. For applications that need the pattern
and modifiers as data, `TokenDecoder` exposes both as slices of its buffer.

The diagnostic `UNDEF_DEADLY` extension uses ID 255 (bytes `3e ff`). It is
intended primarily for testing decoder behavior, not normal data. Both
decoders treat it as an ordinary undef by default. Set
`DecoderOptions.undefDeadlyPolicy("warn")` to warn per encounter and return
undef, or `"die"` to throw; `"undef"` selects the silent default.
`undefDeadlyWarningHandler(...)` accepts a warning consumer (stderr by default).
The object decoder honors `preserveUndef`; the token decoder returns `UNDEF`.
Compliant encoders must never emit this tag. Extension ID 0 is unassigned;
these bytes inside string data remain ordinary data.

### Keyed checksums

A v6 or v7 document can carry a keyed SipHash checksum ("envelope") that the
decoder verifies before decompressing the body or exposing the header. There
are three checksum types, each with its own 16-byte key option:

| option          | algorithm            | tag      |
|-----------------|----------------------|----------|
| `checksumV0Key` | SipHash-2-4          | 8 bytes  |
| `checksumV1Key` | SipHash-2-4-128      | 16 bytes |
| `checksumV2Key` | SipHash-3-6-128      | 16 bytes |

An encoder takes exactly one key, which selects the checksum type it
emits. Keys require protocol version 6 or later. A decoder can hold a key for each
type. Use `SerealChecksum.Policy.fromName(name)` to read a policy from
configuration. Names are case-sensitive. Each separator may be a hyphen or
an underscore, so `verify_if-available` and `verify-if-available` select
the same policy. The lowercase enum names are accepted, as are `allow_unsigned`
for `DIE` and `require` or `require_v1` for `REQUIRE_KEY`.

| policy                          | unsigned document | signed, key for its type | signed, no key / unknown type |
|---------------------------------|-------------------|--------------------------|-------------------------------|
| `VERIFY_IF_AVAILABLE` (default) | accepted          | verified                 | warning, decoded unauthenticated |
| `DIE`                           | accepted          | verified                 | error                         |
| `REQUIRE_KEY`                   | error             | verified                 | error                         |
| `REQUIRE_V2`                    | error             | verified for wire type 1 or higher, otherwise error | error |
| `REQUIRE_V3`                    | error             | verified for wire type 2 or higher, otherwise error | error |
| `IGNORE`                        | accepted          | not verified             | not verified                  |
| `IGNORE_WARN`                   | accepted          | warning, not verified    | warning, not verified         |

A checksum mismatch is always an error when the tag is verified. The
`REQUIRE` policies need at least one key at construction time. Encoders
enforce the same minimum wire type when signing. Warnings
go to `checksumWarningHandler()`, which by default prints `Sereal: <message>`
to standard error, as Perl's `warn` does.

```java
byte[] key = SerealChecksum.prepareKey(secret, null); // 16 bytes, same as Perl's prepare_checksum_key

Encoder encoder = new Encoder(new EncoderOptions()
    .protocolVersion(7)
    .checksumV2Key(key));
byte[] signed = encoder.write(value).getData();

Decoder decoder = new Decoder(new DecoderOptions()
    .checksumV2Key(key)
    .checksumPolicy(SerealChecksum.Policy.DIE));
decoder.setData(signed);
Object decoded = decoder.decode();
```

`SerealChecksum.getChecksum()` returns a document's tag without verifying it,
and `SerealChecksum.validateChecksum()` verifies a document without decoding
it.

Differences from the Perl implementation:

* keys must be exactly 16 bytes (Perl pads or truncates with a warning);
  derive one with `SerealChecksum.prepareKey()`;
* there are no environment defaults (`SEREAL_DEFAULT_KEY`,
  `SEREAL_CHECKSUM_POLICY`, `$Sereal::DefaultKey`): keys and policy are set
  per encoder/decoder, and Perl's `require` alias for `require_key` does not
  exist;
* warnings go through a `Consumer<String>` instead of `warn`;
* the encoders never emit YES/NO or legacy (non-incremental) Snappy, but the
  decoders read them;
* `SerealGenerator` (jackson) does not write `PerlVString` or `Float128`.
