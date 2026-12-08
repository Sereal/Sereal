import os
import re
import struct
import zlib

from sereal import checksum
from sereal import constants as const
from sereal.decoder import (Float128, PerlObject, PerlReference, PerlRegexp, VString, _snappy, _stdlib_zstd,
                            _validate_modifiers, _vstring_components, _zstandard)
from sereal.exception import SrlError

# The native encoder is optional, like the native decoder: SrlEncoder uses
# it when the extension is importable, unless SEREAL_PURE_PYTHON is set to
# a non-empty value other than 0 or an encoder is constructed with
# pure_python=True.
if os.environ.get('SEREAL_PURE_PYTHON', '') not in ('', '0'):
    _csereal = None
else:
    try:
        from sereal import _csereal
    except ImportError:
        _csereal = None
    if _csereal is not None and not hasattr(_csereal, 'setup_encoder'):
        _csereal = None  # an extension built before the encoder existed

_ENCODINGS = {'raw': 0, 'snappy': 2, 'zlib': 3, 'zstd': 4}


class SrlEncoder(object):
    def __init__(self, protocol_version=7, compression='raw', *, checksum_key=None, checksum_type=2,
                 checksum_policy='die', pure_python=False):
        if type(protocol_version) is not int or not 1 <= protocol_version <= 7:
            raise ValueError('protocol_version must be an integer from 1 to 7')
        if compression not in _ENCODINGS:
            raise ValueError('unsupported compression {!r}'.format(compression))
        if (compression == 'zlib' and protocol_version < 3) or (compression == 'zstd' and protocol_version < 4):
            raise ValueError('{} is unavailable in protocol version {}'.format(compression, protocol_version))
        policy = checksum.parse_policy(checksum_policy, checksum_key)
        if checksum_key is not None and protocol_version < 6:
            raise ValueError('keyed checksums require protocol version 6 or later')
        if type(checksum_type) is not int or not 0 <= checksum_type < len(checksum.TAG_LENGTHS):
            raise ValueError('checksum_type must be 0, 1 or 2')
        minimum = checksum.REQUIRED_MODE.get(policy, 0)
        if checksum_type + 1 < minimum:
            raise ValueError('checksum_policy {!r} requires checksum mode v{} or higher'.format(policy, minimum))
        self.protocol_version = protocol_version
        self.compression = compression
        self.checksum_key = checksum_key
        self.checksum_type = checksum_type
        self._native = None if pure_python or _csereal is None else _csereal.encode

    @property
    def uses_native(self):
        """True when this encoder uses the C extension."""
        return self._native is not None

    def encode(self, value, header_data=None):
        if self._native is not None:
            return self._native(self, value, header_data)
        return self._encode(value, header_data)

    def _encode(self, value, header_data=None):
        magic = b'=srl' if self.protocol_version < 3 else b'=\xf3rl'
        version_and_type = (_ENCODINGS[self.compression] << 4) | self.protocol_version
        if self.checksum_key is not None:
            version_and_type |= 0x80
        header = bytearray(magic)
        header.append(version_and_type)
        if header_data is None:
            header.append(0)
        else:
            if self.protocol_version < 2:
                raise SrlError('header user data requires protocol version 2 or later')
            metadata = _BodyEncoder(self.protocol_version, 1)
            metadata.write(header_data, 0)
            _write_varint(header, 1 + len(metadata.data))
            header.append(1)
            header.extend(metadata.data)
        header = bytes(header)
        # V1 addresses include the header. Later offsets are one-based within the body.
        first_offset = len(header) if self.protocol_version == 1 else 1
        body = _BodyEncoder(self.protocol_version, first_offset)
        body.write(value, 0)
        payload = self._compress(bytes(body.data))
        if self.checksum_key is None:
            return header + payload
        prefix = header + bytes([self.checksum_type, checksum.TAG_LENGTHS[self.checksum_type]])
        length = bytearray()
        _write_varint(length, len(payload))
        tag = checksum.digest(self.checksum_key, self.checksum_type, prefix, length, payload)
        return prefix + tag + bytes(length) + payload

    def _compress(self, data):
        if self.compression == 'raw':
            return data
        prefix = bytearray()
        if self.compression == 'zlib':
            compressed = _zlib_compress(data)
            _write_varint(prefix, len(data))
        elif self.compression == 'snappy':
            if _snappy is None:
                raise SrlError('snappy library not installed')
            compressed = _snappy.compress(data)
        else:
            compressed = _zstd_compress(data)
        _write_varint(prefix, len(compressed))
        return bytes(prefix) + compressed


# The helpers below hold the rules for codecs and rare values. The C
# encoder calls them too, so both encoders write the same bytes.

def _zlib_compress(data):
    return zlib.compress(data)


def _zstd_compress(data):
    if _stdlib_zstd is not None:
        return _stdlib_zstd.compress(data)
    if _zstandard is not None:
        return _zstandard.ZstdCompressor(write_content_size=True).compress(data)
    raise SrlError('zstd library not installed')


def _float128_bytes(value, version):
    """The FLOAT_128 tag and its wire bytes."""
    if version < 5 or not isinstance(value.wire_bytes, bytes) or len(value.wire_bytes) != 16:
        raise SrlError('FLOAT_128 requires 16 bytes and protocol version 5 or later')
    return bytes([const.SRL_TYPE_FLOAT_128]) + value.wire_bytes


def _vstring_bytes(value, version):
    """The EXTEND tag, v-string subtype and spelling of a VString."""
    if version < 6:
        raise SrlError('v-strings require protocol version 6 or later')
    components = _vstring_components(value.spelling)
    if not isinstance(value.value, str) or list(map(ord, value.value)) != components:
        raise SrlError('v-string value does not match the spelling')
    spelling = value.spelling.encode('ascii')
    data = bytearray([const.SRL_TYPE_EXTEND,
                      const.SRL_EXT_VSTRING_UTF8 if any(x > 127 for x in components) else const.SRL_EXT_VSTRING_BINARY])
    _write_varint(data, len(spelling))
    data.extend(spelling)
    return bytes(data)


def _regexp_parts(value):
    """The pattern and Perl modifiers to write for a regexp."""
    if isinstance(value, PerlRegexp):
        pattern, modifiers = value
    else:
        flags = value.flags
        modifiers = bytearray()
        for flag, letters in ((re.I, b'i'), (re.M, b'm'), (re.S, b's'), (re.X, b'x'),
                              (re.A, b'aa'), (re.U, b'u'), (re.L, b'l')):
            if flags & flag:
                flags &= ~int(flag)
                modifiers.extend(letters)
        if flags:
            raise SrlError('unsupported Python regexp flags')
        pattern = value.pattern
        modifiers = bytes(modifiers)
    if not isinstance(pattern, (str, bytes)):
        raise SrlError('regexp pattern must be text or bytes')
    _validate_modifiers(modifiers)
    return pattern, modifiers


def _varint_size(value):
    return max(1, (value.bit_length() + 6) // 7)


def _write_varint(data, value):
    while value >= 128:
        data.append((value & 127) | 128)
        value >>= 7
    data.append(value)


class _BodyEncoder(object):
    def __init__(self, version, first_offset):
        self.version = version
        self.first_offset = first_offset
        self.data = bytearray()
        self.references = {}
        self.keys = {}

    def write(self, value, depth):
        if depth >= const.SRL_MAX_RECURSION_DEPTH:
            raise SrlError('nesting exceeds the encoder limit')
        if value is None:
            self.data.append(const.SRL_TYPE_UNDEF)
        elif isinstance(value, bool):
            if self.version >= 5:
                self.data.append(const.SRL_TYPE_YES if value else const.SRL_TYPE_NO)
            else:
                self.data.append(const.SRL_TYPE_TRUE if value else const.SRL_TYPE_FALSE)
        elif isinstance(value, int):
            self.write_integer(value)
        elif isinstance(value, float):
            self.data.append(const.SRL_TYPE_DOUBLE)
            self.data.extend(struct.pack('<d', value))
        elif isinstance(value, Float128):
            self.data.extend(_float128_bytes(value, self.version))
        elif isinstance(value, VString):
            self.data.extend(_vstring_bytes(value, self.version))
        elif isinstance(value, PerlObject):
            self.write_object(value, depth)
        elif isinstance(value, PerlReference):
            if not self.write_backreference(value):
                self.data.append(const.SRL_TYPE_REFN)
                self.references[id(value)] = len(self.data)
                self.write(value.value, depth + 1)
        elif isinstance(value, (re.Pattern, PerlRegexp)):
            self.data.append(const.SRL_TYPE_REFN)
            self.write_regexp(value)
        elif isinstance(value, (str, bytes)):
            self.write_string(value)
        elif isinstance(value, (list, tuple, dict)):
            self.write_aggregate(value, depth)
        else:
            raise SrlError('unsupported Python value of type {}'.format(type(value).__name__))

    def write_integer(self, value):
        if -16 <= value <= 15:
            self.data.append(value & 31)
        elif 0 <= value < 1 << 64:
            self.data.append(const.SRL_TYPE_VARINT)
            _write_varint(self.data, value)
        elif -(1 << 63) <= value < 0:
            if self.version >= 6:
                self.data.append(const.SRL_TYPE_NEG_VARINT)
                _write_varint(self.data, -value)
            else:
                self.data.append(const.SRL_TYPE_ZIGZAG)
                _write_varint(self.data, -2 * value - 1)
        else:
            raise SrlError('integer outside the Sereal 64-bit range')

    def write_string(self, value):
        if isinstance(value, str):
            self.data.append(const.SRL_TYPE_STR_UTF8)
            data = value.encode('utf-8')
        else:
            data = value
            if len(data) < 32:
                self.data.append(const.SRL_TYPE_SHORT_BINARY_0 + len(data))
                self.data.extend(data)
                return
            self.data.append(const.SRL_TYPE_BINARY)
        _write_varint(self.data, len(data))
        self.data.extend(data)

    def write_key(self, key):
        """Write a hash key, as a COPY of its first occurrence when that is
        shorter, as Perl does. Repeated keys are the bulk of most documents."""
        lookup = (type(key), key)
        position = self.keys.get(lookup)
        if position is not None:
            offset = self.first_offset + position
            length = len(key.encode('utf-8')) if isinstance(key, str) else len(key)
            if _varint_size(offset) < length + (_varint_size(length) if isinstance(key, str) or length >= 32 else 0):
                self.data.append(const.SRL_TYPE_COPY)
                _write_varint(self.data, offset)
                return
        else:
            self.keys[lookup] = len(self.data)
        self.write_string(key)

    def write_regexp(self, value):
        pattern, modifiers = _regexp_parts(value)
        self.data.append(const.SRL_TYPE_REGEXP)
        self.write_string(pattern)
        self.write_string(modifiers)

    def write_object(self, obj, depth):
        if self.write_backreference(obj):
            return
        if not isinstance(obj.classname, (str, bytes)):
            raise SrlError('class name must be text or bytes')
        if obj.frozen and (self.version < 2 or not isinstance(obj.data, (list, tuple))):
            raise SrlError('a frozen object requires an array and protocol version 2 or later')
        self.data.append(const.SRL_TYPE_OBJECT_FREEZE if obj.frozen else const.SRL_TYPE_OBJECT)
        self.write_string(obj.classname)
        if (not obj.scalar and isinstance(obj.data, (list, dict, tuple))
                and not isinstance(obj.data, (Float128, VString, PerlRegexp))):
            self.references[id(obj)] = self.references.get(id(obj.data), len(self.data) + 1)
            self.write_aggregate(obj.data, depth)
        else:
            self.data.append(const.SRL_TYPE_REFN)
            self.references[id(obj)] = len(self.data)
            if obj.data is obj:
                raise SrlError('a blessed scalar that refers to itself cannot be encoded')
            if isinstance(obj.data, (re.Pattern, PerlRegexp)):
                self.write_regexp(obj.data)
            else:
                self.write(obj.data, depth + 1)

    def write_backreference(self, value):
        position = self.references.get(id(value))
        if position is None:
            return False
        if position == len(self.data):
            raise SrlError('a scalar reference cannot be its own referent')
        self.data[position] |= const.SRL_TRACK_BIT
        self.data.append(const.SRL_TYPE_REFP)
        _write_varint(self.data, self.first_offset + position)
        return True

    def write_aggregate(self, value, depth):
        if self.write_backreference(value):
            return
        self.data.append(const.SRL_TYPE_REFN)
        self.references[id(value)] = len(self.data)
        self.data.append(const.SRL_TYPE_HASH if isinstance(value, dict) else const.SRL_TYPE_ARRAY)
        _write_varint(self.data, len(value))
        if isinstance(value, dict):
            for key, item in value.items():
                if not isinstance(key, (str, bytes)):
                    raise SrlError('hash keys must be strings or bytes')
                self.write_key(key)
                self.write(item, depth + 1)
        else:
            for item in value:
                self.write(item, depth + 1)


if _csereal is not None:
    _csereal.setup_encoder(SrlError, PerlObject, PerlReference, Float128, VString, PerlRegexp, re.Pattern,
                           SrlEncoder._encode, _float128_bytes, _vstring_bytes, _regexp_parts,
                           _zlib_compress, _zstd_compress)
