# Python security policy

This implementation is experimental. Use it with caution, especially with
untrusted input; it may contain bugs, including security bugs.
We welcome expert help to maintain and improve this port.

The decoder reads protocol versions 1 through 7. It bounds decompressed
bodies with `max_uncompressed_size`, which defaults to 256 MiB. By
default it verifies protected packets and accepts unsigned packets.
To require authentication on every packet, supply a 16-byte `checksum_key`
and set `checksum_policy='require'`. For the full set of checksum policies
and details of the `object_factory` callback, see the [Python README](README.md).

Malformed input should raise a controlled error. Report inputs that crash
the decoder, cause excessive resource use, or bypass documented format
restrictions. A configured `object_factory` runs application code and must
be treated as part of the caller's trust boundary. This implementation's
controls and validation differ from the Perl reference implementation;
applications should bound and validate input according to their needs.

See the [project-wide policy](../SECURITY.md) for reporting and
supported-version guidance.
