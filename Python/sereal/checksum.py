import struct


TAG_LENGTHS = (8, 16, 16)
_WORD_MASK = (1 << 64) - 1
_POLICIES = {
    'verify_if_available': 'verify_if_available',
    'die': 'die',
    'allow_unsigned': 'die',
    'require': 'require_v1',
    'require_key': 'require_v1',
    'require_v1': 'require_v1',
    'require_v2': 'require_v2',
    'require_v3': 'require_v3',
    'ignore': 'ignore',
    'ignore_warn': 'ignore_warn',
}
REQUIRED_MODE = {'require_v1': 1, 'require_v2': 2, 'require_v3': 3}


def parse_policy(name, key, *, require_checksum=False):
    policy = _POLICIES.get(name.replace('-', '_')) if isinstance(name, str) else None
    if policy is None:
        raise ValueError('unknown checksum_policy {!r}'.format(name))
    check_key(key)
    if require_checksum:
        if policy in ('ignore', 'ignore_warn'):
            raise ValueError('require_checksum conflicts with checksum_policy {!r}'.format(name))
        if key is None:
            raise ValueError('require_checksum needs a checksum_key')
        if policy not in REQUIRED_MODE:
            policy = 'require_v1'
    if policy in REQUIRED_MODE and key is None:
        raise ValueError('checksum_policy {!r} requires a checksum_key'.format(name))
    return policy


def check_key(key):
    if key is not None and (not isinstance(key, bytes) or len(key) != 16):
        raise ValueError('checksum_key must be exactly 16 bytes')


def _rotate(word, count):
    return ((word << count) | (word >> (64 - count))) & _WORD_MASK


def _rounds(state, count):
    v0, v1, v2, v3 = state
    for _ in range(count):
        v0 = (v0 + v1) & _WORD_MASK
        v1 = _rotate(v1, 13) ^ v0
        v0 = _rotate(v0, 32)
        v2 = (v2 + v3) & _WORD_MASK
        v3 = _rotate(v3, 16) ^ v2
        v0 = (v0 + v3) & _WORD_MASK
        v3 = _rotate(v3, 21) ^ v0
        v2 = (v2 + v1) & _WORD_MASK
        v1 = _rotate(v1, 17) ^ v2
        v2 = _rotate(v2, 32)
    return v0, v1, v2, v3


def _compress(state, word, count):
    v0, v1, v2, v3 = state
    v0, v1, v2, v3 = _rounds((v0, v1, v2, v3 ^ word), count)
    return v0 ^ word, v1, v2, v3


def digest(key, checksum_type, *parts):
    k0, k1 = struct.unpack('<QQ', key)
    v0, v1, v2, v3 = (k0 ^ 0x736f6d6570736575, k1 ^ 0x646f72616e646f6d,
                      k0 ^ 0x6c7967656e657261, k1 ^ 0x7465646279746573)
    wide = checksum_type != 0
    if wide:
        v1 ^= 0xee
    state = v0, v1, v2, v3
    compression_rounds, final_rounds = (3, 6) if checksum_type == 2 else (2, 4)

    size = 0
    tail = b''
    for part in parts:
        size += len(part)
        if tail:
            take = 8 - len(tail)
            tail += bytes(part[:take])
            if len(tail) < 8:
                continue
            state = _compress(state, int.from_bytes(tail, 'little'), compression_rounds)
            part = part[take:]
        whole_words = len(part) & ~7
        for word, in struct.iter_unpack('<Q', part[:whole_words]):
            state = _compress(state, word, compression_rounds)
        tail = bytes(part[whole_words:])

    last = int.from_bytes(tail, 'little') | ((size & 255) << 56)
    v0, v1, v2, v3 = _compress(state, last, compression_rounds)
    v0, v1, v2, v3 = _rounds((v0, v1, v2 ^ (0xee if wide else 0xff), v3), final_rounds)
    first = v0 ^ v1 ^ v2 ^ v3
    if not wide:
        return struct.pack('<Q', first)
    v0, v1, v2, v3 = _rounds((v0, v1 ^ 0xdd, v2, v3), final_rounds)
    return struct.pack('<QQ', first, v0 ^ v1 ^ v2 ^ v3)


def prepare_checksum_key(secret=b'', salt=b''):
    """Normalize secret bytes to a 16-byte key using Sereal's key derivation."""
    key = digest(b'Call me Ishmael.', 1, b'Out damned spot!', salt)
    return digest(key, 1, b'Luke, I am your father.', secret)
