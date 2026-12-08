"""Checks that only matter for the C decoder: reference counting, stack
depth, offset bookkeeping and agreement with the pure Python decoder."""
import gc
import os
import random
import subprocess
import sys
import tracemalloc
import unittest
import zlib
from unittest import mock

from sereal import decoder as decoder_mod
from sereal.checksum import prepare_checksum_key
from sereal.decoder import PerlObject, PerlReference, SrlDecoder
from sereal.encoder import SrlEncoder
from sereal.exception import SrlError

HEADER = bytes.fromhex('3df3726c0300')
KEY = prepare_checksum_key(b'native tests')

# Option sets that take different paths through the decoder.
OPTIONS = (
    {},
    {'bin_mode_classic': False},
    {'object_factory': PerlObject, 'preserve_references': True, 'preserve_regexps': True,
     'bin_mode_classic': False},
    {'object_factory': lambda classname, data: (classname, data)},
    {'checksum_key': KEY, 'checksum_policy': 'verify_if_available'},
)


def shape(value):
    """Describes a decoded value, including which parts are shared."""
    seen = {}

    def walk(v):
        if isinstance(v, (list, dict, PerlObject, PerlReference)):
            if id(v) in seen:
                return ('seen', seen[id(v)])
            n = seen[id(v)] = len(seen)
            if isinstance(v, list):
                return ('list', n, [walk(x) for x in v])
            if isinstance(v, dict):
                return ('dict', n, [(walk(k), walk(x)) for k, x in v.items()])
            if isinstance(v, PerlObject):
                return ('object', n, walk(v.classname), v.frozen, v.scalar, walk(v.data))
            return ('reference', n, walk(v.value))
        if isinstance(v, tuple):
            return (type(v).__name__, [walk(x) for x in v])
        return (type(v).__name__, repr(v))

    return walk(value)


def outcome(packet, pure, method='decode', **options):
    """Decodes packet with one implementation, describing the result.

    Codec libraries word their errors differently, so only the codec part of
    a decompression error message is kept.
    """
    decoder = SrlDecoder(pure_python=pure, **options)
    try:
        return 'ok', shape(getattr(decoder, method)(packet))
    except SrlError as error:
        message = error.arg
        for codec in ('zlib', 'snappy', 'zstd'):
            prefix = 'bad {} payload: '.format(codec)
            if message.startswith(prefix) and 'exceeds' not in message:
                message = prefix
        return 'error', message


def _valid_packets():
    shared = ['λ', 2**64 - 1, -(2**63), b'\xff\x00', 0.5, None, True]
    graph = {'left': shared, 'right': shared, 'text': 'abc' * 40, 're': PerlObject('Box', {'k': 1})}
    graph['self'] = graph
    ref = PerlReference(7)
    packets = []
    for version in range(1, 8):
        codecs = ['raw', 'snappy'] + (['zlib'] if version >= 3 else []) + (['zstd'] if version >= 4 else [])
        for codec in codecs:
            if codec == 'zstd' and decoder_mod._stdlib_zstd is None and decoder_mod._zstandard is None:
                continue
            if codec == 'snappy' and decoder_mod._snappy is None:
                continue
            signing = [{}] + ([{'checksum_key': KEY, 'checksum_type': t} for t in range(3)]
                              if version >= 6 else [])
            for extra in signing:
                encoder = SrlEncoder(version, codec, **extra)
                metadata = [graph['left'], 'meta'] if version >= 2 else None
                packets.append(encoder.encode([graph, ref, ref, PerlReference(ref)], metadata))
    return packets


@unittest.skipIf(decoder_mod._csereal is None, 'the C extension sereal._csereal is not available')
class TestNative(unittest.TestCase):
    def assertSameOutcome(self, packet, method='decode', **options):
        native = outcome(packet, False, method, **options)
        pure = outcome(packet, True, method, **options)
        self.assertEqual(native, pure, packet.hex())
        return native

    def test_uses_native(self):
        self.assertTrue(SrlDecoder().uses_native)
        self.assertFalse(SrlDecoder(pure_python=True).uses_native)

    def test_environment_forces_pure_python(self):
        code = 'from sereal.decoder import SrlDecoder; print(SrlDecoder().uses_native)'
        for value, expected in (('1', 'False'), ('0', 'True'), ('', 'True')):
            env = dict(os.environ, SEREAL_PURE_PYTHON=value)
            output = subprocess.check_output([sys.executable, '-c', code], env=env, text=True)
            self.assertEqual(output.strip(), expected, value)

    def test_agrees_with_pure_python_on_valid_packets(self):
        for packet in _valid_packets():
            for options in OPTIONS:
                with self.subTest(packet=packet[:6].hex(), options=sorted(options)):
                    for method in ('decode', 'decode_with_header'):
                        self.assertSameOutcome(packet, method, **options)

    def test_agrees_with_pure_python_on_truncations(self):
        for packet in _valid_packets()[::3]:
            for end in range(len(packet)):
                for options in (OPTIONS[0], OPTIONS[2]):
                    self.assertSameOutcome(packet[:end], 'decode_with_header', **options)

    def test_agrees_with_pure_python_on_corruptions(self):
        rng = random.Random(7)
        packets = _valid_packets()
        for _ in range(3000):
            packet = bytearray(rng.choice(packets))
            for _ in range(rng.randint(1, 3)):
                packet[rng.randrange(5, len(packet))] = rng.randrange(256)
            self.assertSameOutcome(bytes(packet), 'decode_with_header', **rng.choice(OPTIONS))

    def test_error_paths_do_not_leak(self):
        corpus = []
        for packet in _valid_packets()[::4]:
            corpus.extend(packet[:end] for end in range(5, len(packet), 7))
        for hex_body in ('2bc096b102', '2ae80701', '42012701', '2080', '41' * 300 + '01',
                         '2905', '2d0501', '514001', '2702fffe', '31616105', '31612860',
                         '422f0301', '4261612f03', '4361612f022f04', '42e1612902',
                         'c201290229022d0401'):
            corpus.append(HEADER + bytes.fromhex(hex_body))

        def run():
            for packet in corpus:
                for options in OPTIONS:
                    try:
                        SrlDecoder(**options).decode_with_header(packet)
                    except SrlError:
                        pass

        run()
        gc.collect()
        tracemalloc.start()
        try:
            run()
            gc.collect()
            baseline = tracemalloc.get_traced_memory()[0]
            for _ in range(5):
                run()
            gc.collect()
            growth = tracemalloc.get_traced_memory()[0] - baseline
        finally:
            tracemalloc.stop()
        self.assertLess(growth, 64 * 1024, 'memory grew by {} bytes'.format(growth))

    def test_deep_nesting_is_rejected_without_recursion(self):
        limit = 200
        # ARRAYREF_1, REFN, ARRAY 1, HASHREF_1 {"a": ...}, OBJECT "Foo", WEAKEN
        for opener in ('41', '28', '2b01', '516161', '2c63466f6f', '30'):
            for depth in (limit - 1, limit + 1, 100000):
                with self.subTest(opener=opener, depth=depth):
                    body = bytes.fromhex(opener) * depth + b'\x01'
                    outcome = self.assertSameOutcome(HEADER + body)
                    if depth > limit:
                        self.assertEqual(outcome[0], 'error')
                        self.assertIn('nesting', outcome[1])

    def test_pad_runs_do_not_count_as_nesting(self):
        self.assertEqual(SrlDecoder().decode(HEADER + b'\x3f' * 100000 + b'\x07'), 7)

    def test_tracked_offsets_in_every_body_layout(self):
        # ARRAYREF_4 [tracked "abc", REFP to it, ALIAS to it, COPY of it]
        def body(offset):
            return bytes([0x44, 0xe3]) + b'abc' + bytes([0x29, offset, 0x2e, offset, 0x2f, offset])

        # v1 offsets count from the start of the document
        packets = [b'=srl\x01\x00' + body(7)]
        for version in range(2, 8):
            magic = b'=srl' if version < 3 else b'=\xf3rl'
            packets.append(magic + bytes([version, 0]) + body(2))
            packets.append(magic + bytes([version, 5]) + b'\x00meta' + body(2))
            if version >= 3:
                compressed = zlib.compress(body(2))
                packets.append(magic + bytes([0x30 | version, 5]) + b'\x00meta'
                               + bytes([len(body(2)), len(compressed)]) + compressed)
        for packet in packets:
            for classic in (True, False):
                with self.subTest(packet=packet.hex(), classic=classic):
                    native = SrlDecoder(bin_mode_classic=classic).decode(packet)
                    pure = SrlDecoder(bin_mode_classic=classic, pure_python=True).decode(packet)
                    self.assertEqual(native, pure)
                    self.assertIs(native[0], native[1])
                    self.assertIs(native[0], native[2])
                    self.assertIsNot(native[0], native[3])

    def test_compressed_and_metadata_offsets(self):
        value = ['abc' * 10, None]
        value[1] = value
        for version in range(1, 8):
            for codec in ('raw', 'snappy', 'zlib', 'zstd'):
                if (codec == 'zlib' and version < 3) or (codec == 'zstd' and version < 4):
                    continue
                if codec == 'zstd' and decoder_mod._stdlib_zstd is None and decoder_mod._zstandard is None:
                    continue
                if codec == 'snappy' and decoder_mod._snappy is None:
                    continue
                with self.subTest(version=version, codec=codec):
                    metadata = [value[0], value[0]] if version >= 2 else None
                    packet = SrlEncoder(version, codec).encode([value, value[0]], metadata)
                    meta, (decoded, text) = SrlDecoder().decode_with_header(packet)
                    self.assertIs(decoded[1], decoded)
                    self.assertEqual(text, value[0])
                    if version >= 2:
                        self.assertEqual(meta, [value[0], value[0]])

    def test_snappy_needs_no_python_binding(self):
        # ARRAYREF_2 [1, "abc"] as one snappy literal, in an incremental
        # snappy document
        body = bytes.fromhex('420163616263')
        stream = bytes([len(body), (len(body) - 1) << 2]) + body
        packet = b'=\xf3rl\x24\x00' + bytes([len(stream)]) + stream
        with mock.patch.object(decoder_mod, '_snappy', None):
            self.assertEqual(SrlDecoder().decode(packet), [1, 'abc'])
            with self.assertRaisesRegex(SrlError, 'snappy library not installed'):
                SrlDecoder(pure_python=True).decode(packet)

    def test_cycles_are_collectable(self):
        graph = {'name': 'node'}
        graph['self'] = graph
        box = PerlObject('Box', {})
        box.data['self'] = box
        ref = PerlReference(None)
        ref.value = [ref]
        packet = SrlEncoder().encode([graph, box, ref])
        decoder = SrlDecoder(object_factory=PerlObject, preserve_references=True)
        decoded = decoder.decode(packet)
        self.assertIs(decoded[0]['self'], decoded[0])
        self.assertIs(decoded[1].data['self'], decoded[1])
        self.assertIs(decoded[2].value[0], decoded[2])
        del decoded
        gc.collect()
        tracemalloc.start()
        try:
            for _ in range(200):
                decoder.decode(packet)
            gc.collect()
            baseline = tracemalloc.get_traced_memory()[0]
            for _ in range(2000):
                decoder.decode(packet)
            gc.collect()
            growth = tracemalloc.get_traced_memory()[0] - baseline
        finally:
            tracemalloc.stop()
        self.assertLess(growth, 64 * 1024)

    def test_callbacks_see_partial_lists_as_pure_python_does(self):
        # tracked ARRAY of 2: [OBJECT "Foo" REFP <the array>, 1]
        packet = HEADER + bytes.fromhex('ab02') + bytes.fromhex('2c63466f6f2901') + b'\x01'
        seen = []

        def factory(classname, data):
            seen.append(list(data))
            return classname

        for pure in (False, True):
            result = SrlDecoder(factory, pure_python=pure).decode(packet)
            self.assertEqual(result, ['Foo', 1])
        self.assertEqual(seen[0], seen[1])

    def test_callback_errors_propagate(self):
        packet = SrlEncoder().encode([PerlObject('Box', {'a': 1})] * 3)

        def factory(classname, data):
            raise KeyError(classname)

        for pure in (False, True):
            with self.assertRaises(KeyError):
                SrlDecoder(factory, pure_python=pure).decode(packet)

    def test_reentrant_decode_from_callback(self):
        inner = SrlEncoder().encode({'inner': [1, 2]})
        packet = SrlEncoder().encode([PerlObject('Box', 1), PerlObject('Box', 2)])
        decoder = SrlDecoder()
        decoder.object_factory = lambda classname, data: (decoder.decode(inner), data)
        self.assertEqual(decoder.decode(packet), [({'inner': [1, 2]}, 1), ({'inner': [1, 2]}, 2)])

    def test_input_buffer_is_locked_during_decode(self):
        packet = bytearray(SrlEncoder().encode([PerlObject('Box', 1)]))

        def factory(classname, data):
            packet.extend(b'\x00' * 100)
            return data

        with self.assertRaises(BufferError):
            SrlDecoder(factory).decode(packet)

    def test_options_are_read_on_each_call(self):
        packet = HEADER + bytes.fromhex('628093')
        decoder = SrlDecoder()
        with self.assertRaises(SrlError):
            decoder.decode(packet)
        decoder.settings['bin_mode_classic'] = False
        self.assertEqual(decoder.decode(packet), b'\x80\x93')
        decoder.checksum_key = b'short'
        with self.assertRaisesRegex(ValueError, '16 bytes'):
            decoder.decode(packet)

    def test_memoryview_and_bytearray_input(self):
        packet = SrlEncoder().encode({'a': [1, 2, 3]})
        for data in (bytearray(packet), memoryview(packet)):
            self.assertEqual(SrlDecoder().decode(data), {'a': [1, 2, 3]})


if __name__ == '__main__':
    unittest.main()
