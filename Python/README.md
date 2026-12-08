# Sereal implementation in Python

Read and write portable Sereal documents with Python 3. The encoder writes
wire version 7 by default and can pin any version from 1 through 7.

### Usage

```python
from sereal.decoder import SrlDecoder
from sereal.encoder import SrlEncoder

data = SrlEncoder(protocol_version=7, compression='zlib').encode({'answer': 42})
value = SrlDecoder().decode(data)
```

For versions 2 through 7, pass an optional second value to `encode` to
store it in the header. `decode_with_header` returns the metadata and the
body as a pair. It returns `None` for absent metadata. Each has its own
reference offsets and can contain shared containers and cycles.

```python
packet = SrlEncoder().encode([1, 2, 3], {'topic': 'measurements'})
metadata, values = SrlDecoder().decode_with_header(packet)
```

Versions 6 and 7 support keyed checksums. Pass a 16-byte `checksum_key`
to the encoder and decoder. `sereal.checksum.prepare_checksum_key(secret,
salt)` derives a compatible key from bytes. The encoder defaults to wire
checksum type 2 and can also write types 0 and 1 with `checksum_type`.

Both constructors accept `checksum_policy`. Hyphens and underscores are
interchangeable at every separator, so `verify_if-available` and
`verify-if-available` select the same policy.

- `die` (the Python default) and `allow_unsigned` accept unprotected
  packets. For protected packets, the decoder requires a supported
  checksum type, a key, and a matching tag.
- `verify-if-available` verifies protected packets when possible. A missing
  key or unknown checksum type triggers a warning and decoding continues.
  A mismatched tag raises an error.
- `require`, `require_key`, and `require_v1` require a key at construction
  and a valid checksum on every packet. `require_v2` and `require_v3` also
  set the weakest checksum mode the encoder can write or the decoder can
  accept. Modes v1, v2, and v3 correspond to wire checksum types 0, 1, and 2.
- `ignore` and `ignore-warn` skip verification. The decoder checks the
  envelope framing under both policies. `ignore-warn` warns when it reads
  a protected packet. The encoder signs whenever you supply a key.

On the decoder, `require_checksum=True` requires at least `require_v1`.
You can combine it with a stronger minimum. Combining it with `ignore`
or `ignore-warn` raises `ValueError`.

### Native extension

The optional C extension `sereal._native` decodes and encodes much
faster than pure Python: on a document of 10,000 small records it
decodes about 50 times faster, on par with `json.loads`, and encodes
about 40 times faster, five times faster than `json.dumps`. `SrlDecoder`
and `SrlEncoder` use it whenever it is importable, with the same
options, values and errors; the encoder writes the same bytes as pure
Python. The extension bundles Snappy, so it reads and writes Snappy
documents without `python-snappy`, and it uses the same zlib and zstd
bindings as pure Python. Its Snappy output, like Perl's, can differ byte
for byte from `python-snappy`'s, though both hold the same document.

Build it in place with `python3 setup.py build_ext --inplace`. Without a
compiler, installation still succeeds and pure Python runs. To force
pure Python, set the `SEREAL_PURE_PYTHON` environment variable to `1` or
pass `pure_python=True` to `SrlDecoder` or `SrlEncoder`. The
`uses_native` property shows which implementation an instance uses.

The C encoder hands values it cannot mirror exactly to pure Python,
which then encodes the whole value again: objects whose `__class__` is
not their type and dictionary subclasses whose `items()` yields
something other than pairs. Methods such subclasses define can run
twice. Subclasses of `int` and `float` are encoded by their value, even
if they override arithmetic or comparison operators.

### Decoder behaviour settings

    object_factory: Function to customize the construction of an object.
        The default function is:
        def _default_object_factory(classname, data):
            return {
                'class': classname,
                'object': data,
            }

    bin_mode_classic: Specify the binary mode to use when decoding BINARY tags.
        If bin_mode_classic is True the decoder will auto decode all BINARY tags as UTF-8 encoded
        If bin_mode_classic is False the decoder will read BINARY tags verbatim as bytes
        The default is True

    max_uncompressed_size: Maximum allowed decompressed body size in bytes for
        compressed documents (0 or None disables the limit).
        The default is 256 MiB (268435456 bytes).

### Miscellaneous

- Compression supports `raw`, incremental `snappy`, `zlib` from v3 and
  `zstd` from v4. Snappy requires `python-snappy`, except when the C
  extension reads or writes it. Zstd uses Python 3.14+
  `compression.zstd` or the `zstandard` package. The decoder also reads
  legacy v1 Snappy packets.
- The encoder accepts `None`, booleans, 64-bit integers, floats, Unicode
  strings, bytes, compiled regular expressions, lists, tuples and
  dictionaries with string or byte keys.
  Array and hash references preserve shared containers and cycles.
- `Float128` carries the 16 wire bytes. `VString` carries the original Perl
  v-string spelling and its string value. Both can be passed back to the
  encoder in versions that define their tags.
- Legacy floating-point values in v1–v6 are read in little-endian order.
- The decoder rejects native `LONG_DOUBLE`. Use `Float128` for portable
  floating-point data wider than a Python float.
- To round-trip Perl objects, use `SrlDecoder(object_factory=PerlObject)`.
  Import `PerlObject` from `sereal.decoder`. Its `classname` and `data`
  fields hold the Perl class name and referent. For an object serialized
  by a Perl `FREEZE` callback, `frozen` is true and `data` holds the
  arguments for the receiving Perl class's `THAW` method.
- Pass `preserve_references=True` to represent Perl scalar references as
  `PerlReference` instances. The `value` attribute holds the referent.
  Repeated references share the wrapper. Lists and dictionaries continue
  to represent ordinary array and hash references.
- The decoder normally returns a compiled `re.Pattern` for a Perl
  regexp. An explicit `object_factory` still receives the `Regexp` class
  and its pattern. The decoder rewrites unnamed captures under Perl's
  `n` as `(?:...)` and keeps named groups and group conditions. Perl's
  named groups `(?<name>...)` and `(?'name'...)` become Python's
  `(?P<name>...)`, and `\k<name>`, `\k{name}` and `\g{name}` become
  `(?P=name)`. Other Perl-only syntax, such as recursion or `\g` with a
  number, may not compile in Python.
- Python uses its own default matching rules for Perl `d` and ignores
  `p`. The `u` flag applies to text patterns and the locale flag `l`
  applies to byte patterns. Perl `xx` becomes `re.VERBOSE`, so blanks
  inside a bracket class stay literal. Patterns Python's engine cannot
  compile raise `SrlError`.
- Pass `preserve_regexps=True` to keep the Perl pattern and modifiers
  as a `PerlRegexp(pattern, modifiers)` that the encoder can write back.
  Use `bin_mode_classic=False` to preserve byte patterns.
- Perl compatibility notes:
  - `BINARY` / `SHORT_BINARY` strings with non-UTF-8 bytes (such as raw bytes or Latin-1 Perl strings) require `bin_mode_classic=False`
  - `OBJECT` / `OBJECTV` / `OBJECT_FREEZE` / `OBJECTV_FREEZE` invoke `object_factory(classname, data)`
  - By default, scalar references decode to their values. Cycles through
    these references may require `preserve_references=True`.
  - Weak references become strong references. Aliased Perl array and hash
    slots become ordinary Python entries.

Run the tests from `Python/` with
`python3 -m unittest discover -s sereal/tests`. Decoder and encoder
tests run against the C extension when it is built and against pure
Python in classes with a `PurePython` suffix. Set `SEREAL_PERL` to a
Perl executable with Sereal on its module search path to run the two-way
interoperability tests.
