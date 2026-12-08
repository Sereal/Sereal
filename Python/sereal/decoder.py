import os
import re
import sys
import warnings
import zlib
from collections import namedtuple
from hmac import compare_digest

from sereal import checksum
from sereal import constants as const
from sereal import reader
from sereal import exception

try:
    from compression import zstd as _stdlib_zstd
except ImportError:
    _stdlib_zstd = None

try:
    import zstandard as _zstandard
except ImportError:
    _zstandard = None

try:
    import snappy as _snappy
except ImportError:
    _snappy = None

# The native decoder is optional: SrlDecoder falls back to the pure Python
# implementation below when it is not built, when SEREAL_PURE_PYTHON is set
# to a non-empty value other than 0, or when a decoder is constructed with
# pure_python=True.
if os.environ.get('SEREAL_PURE_PYTHON', '') not in ('', '0'):
    _native = None
else:
    try:
        from sereal import _native
    except ImportError:
        _native = None


Float128 = namedtuple('Float128', 'wire_bytes')
VString = namedtuple('VString', 'spelling value')
PerlRegexp = namedtuple('PerlRegexp', 'pattern modifiers')
_VSTRING = re.compile(r'v?[0-9_]*(?:\.[0-9][0-9_]*)*\Z')


class PerlObject:
    def __init__(self, classname, data=None, frozen=False, scalar=False):
        self.classname = classname
        self.data = data
        self.frozen = frozen
        self.scalar = scalar


class PerlReference:
    def __init__(self, value=None):
        self.value = value


_PERL_GROUP_NAME = re.compile(r"\(\?(?:<([A-Za-z_]\w*)>|'([A-Za-z_]\w*)')")
_PERL_CONDITION_NAME = re.compile(r"\(\?\((?:<([A-Za-z_]\w*)>|'([A-Za-z_]\w*)')\)")
_PERL_NAMED_BACKREF = re.compile(r"\\(?:k<([A-Za-z_]\w*)>|k'([A-Za-z_]\w*)'|[kg]\{([A-Za-z_]\w*)\})")


def _perl_to_python_pattern(pattern, no_capture=False):
    """Rewrite Perl pattern syntax Python spells differently: named groups
    (?<name>...) and (?'name'...) become (?P<name>...), and named
    backreferences \\k<name>, \\k'name', \\k{name} and \\g{name} become
    (?P=name), and conditions (?(<name>)...) become (?(name)...). With
    no_capture, as under Perl's /n, unnamed capturing groups become (?:...);
    the parentheses of a group condition are not a group. Escapes and
    bracket classes (POSIX classes included) are copied unchanged. pattern may be str or bytes."""
    text = isinstance(pattern, str)
    chars = pattern if text else pattern.decode('latin-1')
    out = []
    i, n = 0, len(chars)
    while i < n:
        c = chars[i]
        if c == '\\':
            m = _PERL_NAMED_BACKREF.match(chars, i)
            if m:
                out.append('(?P={})'.format(m.group(1) or m.group(2) or m.group(3)))
                i = m.end()
            else:
                out.append(chars[i:i + 2])
                i += 2
            continue
        if c == '[':
            j = i + 1
            if j < n and chars[j] == '^':
                j += 1
            if j < n and chars[j] == ']':
                j += 1
            while j < n and chars[j] != ']':
                if chars[j] == '\\':
                    j += 2
                elif chars.startswith('[:', j) and ':]' in chars[j + 2:]:
                    j = chars.index(':]', j + 2) + 2
                else:
                    j += 1
            out.append(chars[i:j + 1])
            i = j + 1
            continue
        if chars.startswith('(?(', i):
            # a group condition: its parentheses are not a capture; Perl
            # names the group as (?(<name>)...) or (?('name')...)
            m = _PERL_CONDITION_NAME.match(chars, i)
            if m:
                out.append('(?({})'.format(m.group(1) or m.group(2)))
                i = m.end()
            else:
                out.append('(?(')
                i += 3
            continue
        if c == '(':
            m = _PERL_GROUP_NAME.match(chars, i)
            if m:
                out.append('(?P<{}>'.format(m.group(1) or m.group(2)))
                i = m.end()
                continue
            out.append(c)
            if no_capture and (i + 1 >= n or chars[i + 1] not in '?*'):
                out.append('?:')
            i += 1
            continue
        out.append(c)
        i += 1
    result = ''.join(out)
    return result if text else result.encode('latin-1')


def _validate_modifiers(modifiers):
    if not isinstance(modifiers, bytes) or len(modifiers) > const.SRL_SHORT_BINARY_LEN:
        raise exception.SrlError('bad regexp: expected short binary modifiers')
    if any(c not in b'msixpndlua' for c in modifiers):
        raise exception.SrlError('bad regexp: unsupported flag')
    charset = bytes(c for c in modifiers if c in b'dlua')
    if charset not in (b'', b'd', b'l', b'u', b'a', b'aa'):
        raise exception.SrlError('bad regexp: conflicting character set modifiers')


def _vstring_components(spelling):
    if not isinstance(spelling, str) or not spelling or not _VSTRING.match(spelling):
        raise exception.SrlError('bad v-string spelling')
    components = []
    for component in spelling.lstrip('v').split('.'):
        value = 0
        for digit in component.replace('_', ''):
            value = (10 * value + int(digit)) & ((1 << 64) - 1)
        components.append(value)
    return components


def _build_vstring(utf8, spelling):
    components = _vstring_components(spelling)
    if utf8 != any(value > 127 for value in components):
        raise exception.SrlError('bad v-string encoding')
    try:
        return VString(spelling, ''.join(chr(value) for value in components))
    except (ValueError, OverflowError) as e:
        raise exception.SrlError('v-string component cannot be represented in Python: {}'.format(e))


def _build_regexp(pattern, modifiers, preserve_regexps):
    _validate_modifiers(modifiers)
    if preserve_regexps:
        return PerlRegexp(pattern, modifiers)
    # Translate Perl's named groups and /n captures before compiling.
    # Python's VERBOSE approximates /xx, and /u and /l depend on the input type.
    flags = modifiers.decode('latin-1')
    pattern = _perl_to_python_pattern(pattern, 'n' in flags)
    text = isinstance(pattern, str)
    supported = {'i': re.I, 'm': re.M, 's': re.S, 'x': re.X, 'a': re.A,
                 'u': re.U if text else 0, 'l': 0 if text else re.L, 'p': 0, 'n': 0, 'd': 0}
    python_flags = 0
    for f in flags:
        if f not in supported:
            raise exception.SrlError('bad regexp: unsupported flag {!r}'.format(f))
        python_flags |= supported[f]
    try:
        return re.compile(pattern, python_flags)
    except (re.error, TypeError, ValueError) as e:
        raise exception.SrlError('bad regexp: {}'.format(e))


# The codec helpers below are shared with the C decoder, which calls them
# so that both decoders accept exactly the same zlib and zstd streams.

def _check_uncompressed_limit(max_size, size, codec_name):
    if max_size and size > max_size:
        raise exception.SrlError(
            'bad {} payload: uncompressed size {} exceeds limit {}'.format(codec_name, size, max_size)
        )


def _zlib_uncompress(compressed_data, uncompressed_len):
    try:
        decomp = zlib.decompressobj()
        uncompressed = decomp.decompress(compressed_data, max_length=uncompressed_len)
        if not decomp.eof or decomp.unconsumed_tail or decomp.unused_data:
            raise exception.SrlError('bad zlib payload: stream length mismatch or trailing data')
        uncompressed += decomp.flush()
    except zlib.error as e:
        raise exception.SrlError('bad zlib payload: {}'.format(e))
    if len(uncompressed) != uncompressed_len:
        raise exception.SrlError(
            'bad zlib payload: declared {} bytes, got {} bytes'.format(uncompressed_len, len(uncompressed))
        )
    return uncompressed


def _zstd_uncompress(compressed_data, max_size, protected):
    if _stdlib_zstd is not None:
        try:
            expected_size = _stdlib_zstd.get_frame_info(compressed_data).decompressed_size
        except _stdlib_zstd.ZstdError as e:
            raise exception.SrlError('bad zstd payload: {}'.format(e))
        if expected_size is None or expected_size == 0:
            raise exception.SrlError('bad zstd payload: missing or empty frame content size')
        _check_uncompressed_limit(max_size, expected_size, 'zstd')
        try:
            decomp = _stdlib_zstd.ZstdDecompressor()
            uncompressed = decomp.decompress(compressed_data, max_length=expected_size)
        except _stdlib_zstd.ZstdError as e:
            raise exception.SrlError('bad zstd payload: {}'.format(e))
        if not decomp.eof or decomp.unused_data or len(uncompressed) != expected_size:
            raise exception.SrlError('bad zstd payload: uncompressed size mismatch')
        return uncompressed

    try:
        expected_size = _zstandard.frame_content_size(compressed_data)
    except _zstandard.ZstdError as e:
        raise exception.SrlError('bad zstd payload: {}'.format(e))
    if expected_size <= 0:
        raise exception.SrlError('bad zstd payload: missing or empty frame content size')
    _check_uncompressed_limit(max_size, expected_size, 'zstd')
    try:
        decomp = _zstandard.ZstdDecompressor()
        if protected:
            uncompressed = decomp.decompress(compressed_data, max_output_size=expected_size, allow_extra_data=False)
        else:
            uncompressed = decomp.decompress(compressed_data, max_output_size=expected_size)
    except _zstandard.ZstdError as e:
        raise exception.SrlError('bad zstd payload: {}'.format(e))
    if len(uncompressed) != expected_size:
        raise exception.SrlError('bad zstd payload: uncompressed size mismatch')
    return uncompressed


class SrlDecoder(object):
    def __init__(self, object_factory=None, *, preserve_regexps=False, preserve_references=False,
                 checksum_key=None, require_checksum=False, checksum_policy='die', pure_python=False,
                 **settings):
        super(SrlDecoder, self).__init__()

        # default decode behaviour settings
        self.settings = {
            const.SETTING_BIN_MODE_CLASSIC: True,
            const.SETTING_MAX_UNCOMPRESSED_SIZE: const.SRL_MAX_UNCOMPRESSED_SIZE,
        }

        for k in self.settings:
            if k in settings:
                self.settings[k] = settings[k]

        max_uncompressed = self.settings[const.SETTING_MAX_UNCOMPRESSED_SIZE]
        if max_uncompressed is not None and max_uncompressed < 0:
            raise ValueError('max_uncompressed_size must be non-negative')

        self.header = {
            'version': None,
            'type': None
        }
        self.reader = None
        self.tracked_items = {}
        self.perl_compatible = False
        self.offset_base = 0
        self.value_start = 0
        self.depth = 0
        # Perl regexps become native patterns unless the caller maps classes
        self._unwrap_regexps = object_factory is None
        self.object_factory = object_factory if object_factory is not None else self._default_object_factory
        self.preserve_regexps = preserve_regexps
        self.preserve_references = preserve_references
        self.checksum_policy = checksum.parse_policy(checksum_policy, checksum_key, require_checksum=require_checksum)
        self.checksum_key = checksum_key
        self.require_checksum = self.checksum_policy in checksum.REQUIRED_MODE
        self.protected = False
        self._native = None if pure_python or _native is None else _native.decode

    @property
    def uses_native(self):
        """True when this decoder uses the C extension."""
        return self._native is not None

    def decode(self, byte_str):
        if self._native is not None:
            return self._native(self, byte_str, False)
        self._start_document(byte_str, read_metadata=False)
        return self._decode_body()

    def decode_with_header(self, byte_str):
        if self._native is not None:
            return self._native(self, byte_str, True)
        metadata = self._start_document(byte_str, read_metadata=True)
        return metadata, self._decode_body()

    def _start_document(self, byte_str, read_metadata):
        self.reader = reader.SrlDocumentReader(byte_str)
        self.tracked_items = {}
        self.blessed_items = {}
        self.scalar_references = {}
        self.depth = 0

        return self._decode_header(read_metadata)

    def _decode_header(self, read_metadata):
        magic = hex(self.reader.read_uint32())
        if magic not in (const.SRL_MAGIC_STRING_UINT_LE, const.SRL_MAGIC_STRING_HIGHBIT_UINT_LE):
            raise exception.SrlError('bad header: invalid magic string')

        doc_version_type = self.reader.read_uint8()
        doc_version = (doc_version_type & 15)
        doc_type = (doc_version_type >> 4) & 15

        if not 1 <= doc_version <= 7:
            raise exception.SrlError('bad header: unsupported protocol version {}'.format(doc_version))
        expected_magic = const.SRL_MAGIC_STRING_UINT_LE if doc_version < 3 else const.SRL_MAGIC_STRING_HIGHBIT_UINT_LE
        if magic != expected_magic:
            raise exception.SrlError('bad header: invalid magic string for protocol version {}'.format(doc_version))

        self.protected = doc_version >= 6 and 8 <= doc_type <= 12
        if self.protected:
            doc_type -= 8
        elif self.require_checksum:
            raise exception.SrlError('a keyed checksum is required')
        if doc_type == const.SRL_ENCODING_RAW:
            pass
        elif doc_type == const.SRL_ENCODING_ZLIB and doc_version >= 3:
            pass
        elif doc_type == const.SRL_ENCODING_SNAPPY_INCREMENTAL or (doc_type == const.SRL_ENCODING_SNAPPY and (doc_version == 1 or self.protected)):
            if _snappy is None:
                raise exception.SrlError('bad header: unsupported document type {} (snappy library not installed)'.format(doc_type))
        elif doc_type == const.SRL_ENCODING_ZSTD:
            if doc_version < 4:
                raise exception.SrlError('bad header: unsupported document type {} for protocol version {}'.format(doc_type, doc_version))
            if _stdlib_zstd is None and _zstandard is None:
                raise exception.SrlError('bad header: unsupported document type {} (zstd library not installed)'.format(doc_type))
        else:
            raise exception.SrlError('bad header: unsupported document type {}'.format(doc_type))

        header_suffix_size = self.reader.read_varint()
        suffix_start = self.reader.tell()
        if header_suffix_size > self.reader.remaining():
            raise exception.SrlError('unexpected end of input in header suffix')
        self.reader.seek(header_suffix_size)
        if self.protected:
            self._verify_checksum()

        self.header['version'] = doc_version
        self.header['type'] = doc_type
        if read_metadata and doc_version >= 2 and header_suffix_size:
            document = self.reader
            suffix = document.contents()[suffix_start:suffix_start + header_suffix_size]
            if suffix[0] & 1:
                self.reader = reader.SrlDocumentReader(suffix[1:])
                self.offset_base = -1
                self.value_start = 0
                try:
                    return self._decode_bytes()
                finally:
                    self.reader = document
                    self.tracked_items = {}
                    self.blessed_items = {}
                    self.scalar_references = {}

    def _verify_checksum(self):
        policy = self.checksum_policy
        if self.checksum_key is None and policy == 'die':
            raise exception.SrlError('keyed checksum envelope requires a checksum_key')
        checksum_type = self.reader.read_uint8()
        known_type = checksum_type < len(checksum.TAG_LENGTHS)
        tag_length = self.reader.read_varint()
        if known_type and tag_length != checksum.TAG_LENGTHS[checksum_type]:
            raise exception.SrlError('invalid checksum length')
        if tag_length > self.reader.remaining():
            raise exception.SrlError('unexpected end of input in checksum')
        tag_start = self.reader.tell()
        self.reader.seek(tag_length)
        tag_end = self.reader.tell()
        payload_length = self.reader.read_varint()
        if payload_length != self.reader.remaining():
            raise exception.SrlError('checksummed payload length mismatch')
        if policy == 'ignore_warn':
            warnings.warn('ignoring checksum authentication by request', stacklevel=5)
        if policy in ('ignore', 'ignore_warn'):
            return
        if not known_type or self.checksum_key is None:
            reason = ('unsupported checksum type {}'.format(checksum_type) if not known_type
                      else 'keyed checksum envelope requires a checksum_key')
            if policy == 'verify_if_available':
                warnings.warn('decoding without authentication: ' + reason, stacklevel=5)
                return
            raise exception.SrlError(reason)
        minimum = checksum.REQUIRED_MODE.get(policy, 0)
        if checksum_type + 1 < minimum:
            raise exception.SrlError('checksum_policy {!r} requires checksum mode v{} or higher'.format(policy, minimum))
        data = self.reader.contents()
        tag = data[tag_start:tag_end]
        actual = checksum.digest(self.checksum_key, checksum_type, data[:tag_start], data[tag_end:])
        if not compare_digest(tag, actual):
            raise exception.SrlError('checksum verification failed')

    def _read_compressed_slice(self, compressed_len, codec_name):
        if compressed_len == 0:
            raise exception.SrlError('bad {} payload: empty compressed data'.format(codec_name))
        if compressed_len > self.reader.remaining():
            raise exception.SrlError('bad {} payload: compressed size exceeds remaining input'.format(codec_name))
        return self.reader.read_bin(compressed_len)

    def _check_uncompressed_limit(self, size, codec_name):
        _check_uncompressed_limit(self.settings[const.SETTING_MAX_UNCOMPRESSED_SIZE], size, codec_name)

    def _decompress_zlib(self):
        """Decompress a type-3 Sereal zlib payload (<uncompressed_len><compressed_len><blob>)."""
        uncompressed_len = self.reader.read_varint()
        self._check_uncompressed_limit(uncompressed_len, 'zlib')
        compressed_len = self.reader.read_varint()
        compressed_data = self._read_compressed_slice(compressed_len, 'zlib')
        if uncompressed_len == 0:
            raise exception.SrlError('bad zlib payload: empty uncompressed size')
        return _zlib_uncompress(compressed_data, uncompressed_len)

    def _decompress_zstd(self):
        """Decompress a type-4 Sereal zstd payload (<compressed_len><blob>)."""
        compressed_len = self.reader.read_varint()
        compressed_data = self._read_compressed_slice(compressed_len, 'zstd')
        return _zstd_uncompress(compressed_data, self.settings[const.SETTING_MAX_UNCOMPRESSED_SIZE],
                                self.protected)

    def _decompress_snappy(self, doc_type):
        if doc_type == const.SRL_ENCODING_SNAPPY:
            compressed_len = self.reader.remaining()
        else:
            compressed_len = self.reader.read_varint()
        compressed_data = self._read_compressed_slice(compressed_len, 'snappy')
        expected_size = reader.SrlDocumentReader(compressed_data).read_varint()
        self._check_uncompressed_limit(expected_size, 'snappy')
        try:
            uncompressed = _snappy.uncompress(compressed_data)
        except Exception as e:
            raise exception.SrlError('bad snappy payload: {}'.format(e))
        if len(uncompressed) != expected_size:
            raise exception.SrlError('bad snappy payload: uncompressed size mismatch')
        return uncompressed

    def _decode_body(self):
        doc_type = self.header['type']
        doc_version = self.header['version']
        header_size = self.reader.tell()
        self.offset_base = 0 if doc_version == 1 else header_size - 1
        if doc_type != const.SRL_ENCODING_RAW:
            if doc_type == const.SRL_ENCODING_ZLIB:
                uncompressed = self._decompress_zlib()
            elif doc_type == const.SRL_ENCODING_ZSTD:
                uncompressed = self._decompress_zstd()
            elif doc_type in (const.SRL_ENCODING_SNAPPY, const.SRL_ENCODING_SNAPPY_INCREMENTAL):
                uncompressed = self._decompress_snappy(doc_type)
            else:
                raise exception.SrlError('bad header: unsupported document type {}'.format(doc_type))
            self._check_payload_end()
            self.reader = reader.SrlDocumentReader(uncompressed)
            # V1 offsets include the header even when only the decompressed body remains.
            self.offset_base = -header_size if doc_version == 1 else -1
        if doc_version == 7:
            self._read_declaration()
        self.value_start = self.reader.tell()
        value = self._decode_bytes()
        self._check_payload_end()
        return value

    def _check_payload_end(self):
        if self.protected and self.reader.remaining():
            raise exception.SrlError('checksummed payload contains trailing bytes')

    def _read_declaration(self):
        if self.reader.remaining() < 2:
            return
        start = self.reader.tell()
        if (self.reader.read_uint8(), self.reader.read_uint8()) != (const.SRL_TYPE_EXTEND, const.SRL_EXT_DECLARE):
            self.reader.seek(start, os.SEEK_SET)
            return
        payload = reader.SrlDocumentReader(self.reader.read_bin(self.reader.read_varint()))
        kind = payload.read_varint()
        if kind != 1 or payload.remaining() != 2:
            raise exception.SrlError('bad declaration: unsupported kind or descriptor length')
        format_id = payload.read_uint8() & 0x7f
        storage_size = payload.read_uint8()
        if format_id not in (1, 2, 3, 4, 127) or storage_size == 0:
            raise exception.SrlError('bad declaration: invalid native LONG_DOUBLE descriptor')

    def _require_version(self, min_version, name):
        if self.header['version'] < min_version:
            raise exception.SrlError('{} requires protocol version {}'.format(name, min_version))

    def _decode_tag(self, tag, track_pos, perl_object):
        if tag >= const.SRL_TYPE_POS_0 and tag < const.SRL_TYPE_POS_0 + 16:
            return int(tag)

        elif tag >= const.SRL_NEG_16 and tag < const.SRL_NEG_16 + 16:
            return int(tag) - 32

        elif tag == const.SRL_TYPE_FLOAT:
            return self.reader.read_float()

        elif tag == const.SRL_TYPE_DOUBLE:
            return self.reader.read_double()

        elif tag == const.SRL_TYPE_FLOAT_128:
            self._require_version(5, 'FLOAT_128')
            return Float128(self.reader.read_bin(16))

        elif tag == const.SRL_TYPE_LONG_DOUBLE:
            raise exception.SrlError('native LONG_DOUBLE is unsupported')

        elif tag == const.SRL_TYPE_VARINT:
            return self.reader.read_varint()

        elif tag == const.SRL_TYPE_ZIGZAG:
            return self._decode_zigzag()

        elif tag == const.SRL_TYPE_NEG_VARINT:
            self._require_version(6, 'NEG_VARINT')
            magnitude = self.reader.read_varint()
            if not 0 < magnitude <= 1 << 63:
                raise exception.SrlError('bad NEG_VARINT: magnitude out of range')
            return -magnitude

        elif tag == const.SRL_TYPE_EXTEND:
            return self._decode_extend()

        elif tag == const.SRL_TYPE_UNDEF:
            return None

        elif tag == const.SRL_TYPE_BINARY:
            return self._decode_binary()

        elif tag == const.SRL_TYPE_STR_UTF8:
            return self._decode_str_utf8()

        elif tag == const.SRL_TYPE_REFN:
            return self._decode_bytes(perl_object=perl_object, as_referent=True)

        elif tag == const.SRL_TYPE_REFP:
            return self._decode_refp()

        elif tag == const.SRL_TYPE_HASH:
            ln = self.reader.read_varint()
            return self._decode_hash(ln, track_pos)

        elif tag == const.SRL_TYPE_ARRAY:
            ln = self.reader.read_varint()
            return self._decode_array(ln, track_pos)

        elif tag in (const.SRL_TYPE_OBJECT, const.SRL_TYPE_OBJECTV):
            return self._decode_object(tag, track_pos, frozen=False)

        elif tag == const.SRL_TYPE_ALIAS:
            return self._decode_refp(alias=True)

        elif tag == const.SRL_TYPE_WEAKEN:
            return self._decode_bytes()

        elif tag in (const.SRL_TYPE_OBJECT_FREEZE, const.SRL_TYPE_OBJECTV_FREEZE):
            self._require_version(2, 'OBJECT_FREEZE')
            return self._decode_object(tag, track_pos, frozen=True)

        elif tag == const.SRL_TYPE_REGEXP:
            return self._decode_regexp()

        elif tag == const.SRL_TYPE_CANONICAL_UNDEF:
            self._require_version(3, 'CANONICAL_UNDEF')
            return None

        elif tag == const.SRL_TYPE_FALSE:
            return False

        elif tag == const.SRL_TYPE_TRUE:
            return True

        elif tag in (const.SRL_TYPE_NO, const.SRL_TYPE_YES):
            self._require_version(5, 'NO and YES')
            return tag == const.SRL_TYPE_YES

        elif tag == const.SRL_TYPE_COPY:
            return self._get_copy()

        elif tag >= const.SRL_TYPE_ARRAYREF_0 and tag < const.SRL_TYPE_ARRAYREF_0 + 16:
            ln = tag & 15
            return self._decode_array(ln, track_pos)

        elif tag >= const.SRL_TYPE_HASHREF_0 and tag < const.SRL_TYPE_HASHREF_0 + 16:
            ln = tag & 15
            return self._decode_hash(ln, track_pos)

        elif tag >= const.SRL_TYPE_SHORT_BINARY_0 and tag < const.SRL_TYPE_SHORT_BINARY_0 + 32:
            # Note: self.reader.read_str() automatically decodes as utf-8.
            # Thus, this returns a string, instead of returning bytes.
            return self._decode_short_binary(tag)

        else:
            raise exception.SrlError('bad tag: unsupported tag {}'.format(tag))

    def _decode_bytes(self, force_track_pos=False, perl_object=None, as_referent=False):
        track_pos = None
        tag = self.reader.read_uint8()
        while (tag & ~const.SRL_TRACK_BIT) == const.SRL_TYPE_PAD:
            tag = self.reader.read_uint8()

        if (tag & const.SRL_TRACK_BIT) != 0 or force_track_pos:
            tag = tag & ~const.SRL_TRACK_BIT
            track_pos = self.reader.tell() - 1 - self.offset_base
            if perl_object is not None:
                self.blessed_items[track_pos] = perl_object

        cell = None
        bare_referent = tag in (const.SRL_TYPE_ARRAY, const.SRL_TYPE_HASH, const.SRL_TYPE_REGEXP)
        if perl_object is not None and as_referent and not bare_referent:
            perl_object.scalar = True
            perl_object = None
            as_referent = False
        if self.preserve_references and (as_referent or track_pos is not None):
            # A bare array, hash or regexp already maps to a Python reference type.
            if not bare_referent:
                cell = PerlReference()
                if track_pos is not None:
                    self.scalar_references[track_pos] = cell

        self.depth += 1
        if self.depth > const.SRL_MAX_RECURSION_DEPTH:
            raise exception.SrlError('bad document: nesting deeper than {}'.format(const.SRL_MAX_RECURSION_DEPTH))
        item = self._decode_tag(tag, track_pos, perl_object)
        self.depth -= 1

        self._track_item(track_pos, item)
        if cell is not None:
            cell.value = item
            if as_referent:
                return cell
        return item

    def _get_copy(self):
        tag_pos = self.reader.tell() - 1
        offset = self.reader.read_varint()
        copy_pos = offset + self.offset_base
        if copy_pos < self.value_start or copy_pos >= tag_pos:
            raise exception.SrlError('bad copy tag: offset {} is not before the copy tag'.format(offset))

        curr_pos = self.reader.tell()
        end = self.reader.length
        self.reader.seek(copy_pos, os.SEEK_SET)
        # Both the length prefix and the string payload must precede COPY.
        self.reader.length = tag_pos
        try:
            tag = self.reader.read_uint8() & ~const.SRL_TRACK_BIT
            if tag >= const.SRL_TYPE_SHORT_BINARY_0:
                return self._decode_short_binary(tag)
            if tag == const.SRL_TYPE_BINARY:
                return self._decode_binary()
            if tag == const.SRL_TYPE_STR_UTF8:
                return self._decode_str_utf8()
            raise exception.SrlError('bad copy tag: target at offset {} is not a string'.format(offset))
        finally:
            self.reader.length = end
            self.reader.seek(curr_pos, os.SEEK_SET)

    def _decode_array(self, ln, track_pos):
        # every element takes at least one byte
        if ln > self.reader.remaining():
            raise exception.SrlError('bad array: count {} exceeds remaining input'.format(ln))
        a = []
        self._track_item(track_pos, a)

        for i in range(0, ln):
            a.append(self._decode_bytes())

        return a

    def _decode_hash(self, ln, track_pos):
        # every key and every value takes at least one byte
        if ln * 2 > self.reader.remaining():
            raise exception.SrlError('bad hash: count {} exceeds remaining input'.format(ln))
        h = {}
        self._track_item(track_pos, h)

        for i in range(0, ln):
            key = self._decode_bytes()
            try:
                hash(key)
            except TypeError:
                raise exception.SrlError('bad hash key: unhashable {}'.format(type(key).__name__))
            h[key] = self._decode_bytes()

        return h

    def _decode_object(self, tag, track_pos, frozen):
        if tag in (const.SRL_TYPE_OBJECT, const.SRL_TYPE_OBJECT_FREEZE):
            name = self._decode_bytes(force_track_pos=True)
        else:
            name = self._get_tracked_item(self.reader.read_varint())
        if self.object_factory is PerlObject:
            obj = PerlObject(name, frozen=frozen)
            if track_pos is not None:
                self.blessed_items[track_pos] = obj
            # Backreferences to the underlying hash or array denote the blessed object.
            obj.data = self._decode_bytes(perl_object=obj)
            return obj
        data = self._decode_bytes()
        # Perl blesses every regexp into Regexp, which a pattern already says.
        # An explicit object_factory still sees it, as it always has.
        if (self._unwrap_regexps and name in ('Regexp', b'Regexp')
                and isinstance(data, (re.Pattern, PerlRegexp))):
            return data
        return self.object_factory(classname=name, data=data)

    @staticmethod
    def _default_object_factory(classname, data):
        return {
            'class': classname,
            'object': data,
        }

    def _decode_zigzag(self):
        uv = self.reader.read_varint()
        iv = (uv >> 1) ^ (-(uv & 1))
        return iv

    def _decode_extend(self):
        self._require_version(6, 'EXTEND')
        tag = self.reader.read_uint8()
        if tag == const.SRL_EXT_DECLARE:
            raise exception.SrlError('bad declaration: only allowed before the v7 body value')
        if tag == const.SRL_EXT_UNDEF_DEADLY:
            return None
        if tag not in (const.SRL_EXT_VSTRING_BINARY, const.SRL_EXT_VSTRING_UTF8):
            raise exception.SrlError('bad EXTEND: unsupported extended tag {}'.format(tag))
        spelling = self.reader.read_str(self.reader.read_varint(), 'ascii')
        return _build_vstring(tag == const.SRL_EXT_VSTRING_UTF8, spelling)

    def _decode_str_utf8(self):
        ln = self.reader.read_varint()
        return self.reader.read_str(ln)

    def _decode_regexp(self):
        pattern = self._decode_bytes()
        flag_tag = self.reader.read_uint8()
        if not isinstance(pattern, (str, bytes)) or not const.SRL_TYPE_SHORT_BINARY_0 <= flag_tag < const.SRL_TRACK_BIT:
            raise exception.SrlError('bad regexp: expected a pattern and short binary modifiers')
        modifiers = self.reader.read_bin(flag_tag - const.SRL_TYPE_SHORT_BINARY_0)
        return _build_regexp(pattern, modifiers, self.preserve_regexps)

    def _decode_binary(self):
        return self._read_binary_payload(self.reader.read_varint())

    def _decode_short_binary(self, tag):
        return self._read_binary_payload(tag & const.SRL_SHORT_BINARY_LEN)

    def _read_binary_payload(self, ln):
        if self.settings[const.SETTING_BIN_MODE_CLASSIC]:
            return self.reader.read_str(ln)
        return self.reader.read_bin(ln)

    def _track_item(self, track_pos, item):
        if track_pos is None:
            return item
        self.tracked_items[track_pos] = item
        return item

    def _get_tracked_item(self, key):
        if key not in self.tracked_items:
            raise exception.SrlError('bad offset: {} is not a tracked item'.format(key))
        return self.tracked_items[key]

    def _decode_refp(self, alias=False):
        key = self.reader.read_varint()
        if key in self.blessed_items:
            return self.blessed_items[key]
        if not alias and key in self.scalar_references:
            return self.scalar_references[key]
        return self._get_tracked_item(key)


if _native is not None:
    _native.setup(sys.modules[__name__], exception.SrlError, PerlObject, PerlReference, Float128,
                   re.Pattern, PerlRegexp, _build_regexp, _build_vstring, SrlDecoder._default_object_factory,
                   _zlib_uncompress, _zstd_uncompress)
