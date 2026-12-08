# JavaScript security policy

This implementation is experimental. Use it with caution, especially with
untrusted input; it may contain bugs, including security bugs.
We welcome expert help to maintain and improve this port.

This implementation reads and writes portable values in protocol versions
1 through 7. To require authenticated input, configure the decoder with a
16-byte `checksumKey` and `requireChecksum: true`. The decoder verifies
the checksum before interpreting metadata or decompressing the body.
Applications should validate decoded values according to their own schema.

Use `maxUncompressedSize` to limit the number of bytes produced when
decompressing a body. The default is 256 MiB. Apply a separate limit to
incoming packet sizes. See the [JavaScript README](README.md) for codec
availability and supported values.

Malformed input should produce a controlled error. Report inputs that crash
the decoder, cause excessive resource use, or produce unexpected values.
This implementation has a different maturity and feature set from the Perl
reference implementation; its security controls should not be assumed to
match Perl's. Apply input size and provenance checks in the calling
application.

See the [project-wide policy](../SECURITY.md) for reporting and
supported-version guidance.
