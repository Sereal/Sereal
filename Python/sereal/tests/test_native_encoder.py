"""Checks that only matter for the C encoder: agreement with encoder.py
byte for byte, reference counting, nesting limits, callbacks and large
inputs."""
import collections
import gc
import math
import os
import re
import subprocess
import sys
import tracemalloc
import unittest
from unittest import mock

from sereal import encoder as encoder_mod
from sereal.checksum import prepare_checksum_key
from sereal.decoder import Float128, PerlObject, PerlReference, PerlRegexp, SrlDecoder, VString
from sereal.encoder import SrlEncoder
from sereal.exception import SrlError

KEY = prepare_checksum_key(b'native encoder tests')


def outcome(value, header=None, pure=False, **options):
    try:
        return 'ok', SrlEncoder(pure_python=pure, **options).encode(value, header)
    except SrlError as error:
        return 'error', 'SrlError', error.arg
    except Exception as error:
        return 'error', type(error).__name__, str(error)


def option_sets():
    """Every version, codec and checksum type, except snappy, whose bytes
    depend on the library."""
    for version in range(1, 8):
        codecs = ['raw'] + (['zlib'] if version >= 3 else [])
        if version >= 4 and (encoder_mod._stdlib_zstd is not None or encoder_mod._zstandard is not None):
            codecs.append('zstd')
        for codec in codecs:
            yield dict(protocol_version=version, compression=codec)
            if version >= 6:
                for checksum_type in range(3):
                    yield dict(protocol_version=version, compression=codec, checksum_key=KEY,
                               checksum_type=checksum_type)


class Str(str):
    pass


class Bytes(bytes):
    pass


class Int(int):
    pass


class List(list):
    pass


class Dict(dict):
    pass


class Spoof:
    __class__ = list

    def __len__(self):
        return 2

    def __iter__(self):
        return iter(['spoofed', 2])


def sample_values():
    shared = ['λ', 2**64 - 1, -(2**63), b'\xff\x00', 0.5, None, True]
    graph = {'left': shared, 'right': shared, 'text': 'abc' * 40, 'obj': PerlObject('Box', {'k': 1})}
    graph['self'] = graph
    box = PerlObject('Box', {})
    box.data['self'] = box
    ref = PerlReference(7)
    ordered = collections.OrderedDict([('a', 1), ('b', 2), ('c', 3)])
    ordered.move_to_end('a')
    rows = [{'id': n, 'name': 'x' * (n % 40), b'raw': n, 'λ': -n, 'k' * 200: n} for n in range(300)]
    return [
        None, True, False, 0, -1, 15, -16, 16, -17, 2**63, 2**64 - 1, -(2**63), 0.0, -0.0, math.inf,
        -math.inf, math.nan, 1e-310, '', 'abc', 'λ' * 100, '😀', b'', b'x' * 31, b'x' * 32, (), [], {},
        (1, (2, (3,))), graph, [box, box], [ref, ref, PerlReference(ref)], rows, ordered,
        Float128(bytes(range(16))), VString('v65.955', 'Aλ'), re.compile('a+b', re.I | re.M | re.S | re.X),
        re.compile(b'x', re.A), PerlRegexp(b'xy', b'aanxx'), PerlObject('Ice', [1, 'two'], frozen=True),
        PerlObject(b'Scalar', 5, scalar=True), PerlObject('Pattern', re.compile('q')),
        PerlObject('Tuple', Float128(bytes(16))), [Str('sub'), Bytes(b'sub'), Int(5), List([1]), Dict(a=1)],
        {Str('k'): 1, 'k': 2, Bytes(b'k'): 3, b'k': 4, 'λλλλ': [{'λλλλ': 1}, {Str('λλλλ'): 2}]},
        [Spoof(), {'spoof': Spoof()}],
    ]


def failing_values():
    cycle = PerlReference(None)
    cycle.value = cycle
    selfish = PerlObject('Self', None, scalar=True)
    selfish.data = selfish
    return [
        2**64, -(2**63) - 1, [1, {2: 3}], {(1,): 2}, set(), object(), [1, [2, [3, object()]]],
        Float128(b'short'), Float128('x' * 16), VString('v1.2', 'bad'), VString('nonsense', ''),
        PerlRegexp(1, b''), PerlRegexp('x', b'zz'), PerlRegexp('x', 'i'),
        PerlObject(1, {}), PerlObject('Ice', {}, frozen=True), cycle, selfish, '\ud800', {'\udfff': 1},
        [{'a': 1}, {'a': '\ud800'}], {'ok': [1, 2], 'bad': [{'x': {1, 2}}]},
    ]


class Exploding(list):
    def __iter__(self):
        raise KeyError('iteration failed')


class ExplodingItems(dict):
    def items(self):
        raise KeyError('items failed')


class ExplodingLength(list):
    def __len__(self):
        raise KeyError('length failed')


@unittest.skipIf(encoder_mod._csereal is None, 'the C extension sereal._csereal is not available')
class TestNativeEncoder(unittest.TestCase):
    def assertSameOutcome(self, value, header=None, **options):
        native = outcome(value, header, **options)
        pure = outcome(value, header, pure=True, **options)
        self.assertEqual(native, pure)
        return native

    def test_uses_native(self):
        self.assertTrue(SrlEncoder().uses_native)
        self.assertFalse(SrlEncoder(pure_python=True).uses_native)

    def test_environment_forces_pure_python(self):
        code = 'from sereal.encoder import SrlEncoder; print(SrlEncoder().uses_native)'
        for value, expected in (('1', 'False'), ('0', 'True'), ('', 'True')):
            env = dict(os.environ, SEREAL_PURE_PYTHON=value)
            output = subprocess.check_output([sys.executable, '-c', code], env=env, text=True)
            self.assertEqual(output.strip(), expected, value)

    def test_agrees_with_pure_python(self):
        values = sample_values()
        header = [values[29], {'meta': 'λ'}, values[29]]
        for options in option_sets():
            for value in values:
                with self.subTest(options=options, value=repr(value)[:60]):
                    result = self.assertSameOutcome(value, **options)
                    if options['protocol_version'] == 7:
                        self.assertEqual(result[0], 'ok')
                    if options['protocol_version'] >= 2:
                        self.assertSameOutcome(value, header, **options)

    def test_errors_agree_with_pure_python(self):
        for value in failing_values():
            for version in (1, 4, 7):
                with self.subTest(value=repr(value)[:60], version=version):
                    result = self.assertSameOutcome(value, protocol_version=version)
                    self.assertEqual(result[0], 'error')
                    self.assertSameOutcome(1, value, protocol_version=version)
        self.assertSameOutcome(1, 2, protocol_version=1)

    def test_snappy_without_python_snappy(self):
        value = [{'id': n, 'text': 'abc' * n} for n in range(200)]
        with mock.patch.object(encoder_mod, '_snappy', None):
            for version in range(1, 8):
                with self.subTest(version=version):
                    wire = SrlEncoder(version, 'snappy').encode(value)
                    self.assertEqual(SrlDecoder().decode(wire), value)
                    raw = SrlEncoder(version).encode(value)
                    self.assertEqual(wire[:4], raw[:4])
                    self.assertEqual(wire[4], raw[4] | 0x20)
            with self.assertRaisesRegex(SrlError, 'snappy library not installed'):
                SrlEncoder(compression='snappy', pure_python=True).encode(value)

    def test_snappy_with_checksum(self):
        wire = SrlEncoder(compression='snappy', checksum_key=KEY).encode(['signed', 1])
        self.assertEqual(SrlDecoder(checksum_key=KEY, require_checksum=True).decode(wire), ['signed', 1])

    def test_missing_codec_errors_agree(self):
        with mock.patch.object(encoder_mod, '_stdlib_zstd', None), \
                mock.patch.object(encoder_mod, '_zstandard', None):
            result = self.assertSameOutcome([1], compression='zstd')
            self.assertEqual(result, ('error', 'SrlError', 'zstd library not installed'))
            # an error in the value wins over the missing codec
            result = self.assertSameOutcome([object()], compression='zstd')
            self.assertEqual(result[2], 'unsupported Python value of type object')

    def test_codec_errors_propagate(self):
        class BadZlib:
            @staticmethod
            def compress(data):
                raise MemoryError('codec failed')

        with mock.patch.object(encoder_mod, 'zlib', BadZlib):
            self.assertEqual(self.assertSameOutcome([1], compression='zlib'),
                             ('error', 'MemoryError', 'codec failed'))

    def test_deep_nesting_matches_pure_python(self):
        limit = 200
        wrappers = (lambda v: [v], lambda v: (v,), lambda v: {'k': v}, PerlReference,
                    lambda v: PerlObject('Box', [v]), lambda v: PerlObject('S', v, scalar=True))
        for number, wrap in enumerate(wrappers):
            for depth in (limit - 1, limit, limit + 1, 5000):
                with self.subTest(wrapper=number, depth=depth):
                    value = 1
                    for _ in range(depth):
                        value = wrap(value)
                    result = self.assertSameOutcome(value)
                    self.assertEqual(result[0], 'error' if depth >= limit else 'ok')
                    if depth >= limit:
                        self.assertIn('nesting', result[2])

    def test_cycles_and_sharing(self):
        a = []
        a.append(a)
        b = {}
        b['b'] = [b, b]
        c = PerlReference(None)
        c.value = [c, c]
        d = PerlObject('D', [])
        d.data.append(d)
        e = PerlObject('E', None, scalar=True)
        e.data = PerlReference(e)
        shared = [1]
        f = PerlObject('F', shared)
        for value in (a, b, c, d, e, [shared, f, f, shared], [f, shared]):
            for options in option_sets():
                self.assertEqual(self.assertSameOutcome(value, **options)[0], 'ok')
        decoded = SrlDecoder(object_factory=PerlObject, preserve_references=True).decode(SrlEncoder().encode(c))
        self.assertIs(decoded.value[0], decoded)

    def test_callback_errors_propagate(self):
        for value in (Exploding([1]), {'a': [ExplodingItems(a=1)]}, [ExplodingLength([1])]):
            with self.subTest(value=type(value).__name__):
                self.assertEqual(self.assertSameOutcome(value)[:2], ('error', 'KeyError'))

    def test_reentrant_encode_from_callback(self):
        class Nested(list):
            def __iter__(self):
                yield SrlEncoder().encode({'inner': [1, 2]})
                yield SrlEncoder(pure_python=True).encode(PerlObject('Box', [1]))

        self.assertEqual(self.assertSameOutcome([Nested(), Nested()])[0], 'ok')

    def test_mutation_during_encode(self):
        def run(pure):
            outer = [1, 2, 3]
            table = {'a': 1, 'b': 2}

            class Mutator(list):
                def __iter__(self):
                    outer.append('appended')
                    del outer[0]
                    table['c'] = 3
                    return iter([7])

            outer.insert(1, Mutator())
            return outcome([outer, {'x': Mutator(), 'table': table}], pure=pure), outcome(table, pure=pure)

        self.assertEqual(run(False), run(True))
        mutated = {'a': 1}

        class Grow(list):
            def __iter__(self):
                mutated['new'] = 1
                return iter(())

        mutated['grow'] = Grow()
        native = outcome(mutated)
        del mutated['new']
        pure = outcome(mutated, pure=True)
        self.assertEqual(native, pure)
        self.assertEqual(native[:2], ('error', 'RuntimeError'))

    def test_spoofed_class_falls_back_to_pure_python(self):
        value = [Spoof(), {'k': Spoof()}]
        self.assertEqual(SrlEncoder().encode(value), SrlEncoder(pure_python=True).encode(value))
        self.assertEqual(SrlDecoder().decode(SrlEncoder().encode(value)),
                         [['spoofed', 2], {'k': ['spoofed', 2]}])

    def test_options_are_read_on_each_call(self):
        encoder = SrlEncoder()
        value = [1, 'two', {'three': 3}]
        for attribute, setting in (('protocol_version', 3), ('compression', 'zlib'), ('checksum_key', KEY),
                                   ('checksum_type', 0), ('protocol_version', 6)):
            setattr(encoder, attribute, setting)
            pure = SrlEncoder(pure_python=True)
            pure.__dict__.update({k: v for k, v in encoder.__dict__.items() if k != '_native'})
            self.assertEqual(encoder.encode(value), pure.encode(value), attribute)
        # values __init__ would reject behave as in pure Python
        for attribute, setting, error in (('compression', 'lz4', KeyError), ('checksum_type', 3, IndexError),
                                          ('checksum_key', b'short', Exception)):
            encoder = SrlEncoder(checksum_key=KEY)
            setattr(encoder, attribute, setting)
            with self.subTest(attribute=attribute), self.assertRaises(error):
                encoder.encode(value)
        encoder = SrlEncoder()
        encoder.protocol_version = True
        self.assertEqual(encoder.encode(value), SrlEncoder(1).encode(value))

    def test_references_are_released(self):
        values = [[], {}, PerlReference(1), PerlObject('X', {}), 'text' * 10, 2**60]
        graph = [values, values, {'v': values}]
        before = [sys.getrefcount(v) for v in values]
        for _ in range(10):
            SrlEncoder().encode(graph)
            for bad in (object(), 2**70):
                values.append(bad)
                with self.assertRaises(SrlError):
                    SrlEncoder().encode(graph)
                values.pop()
        self.assertEqual([sys.getrefcount(v) for v in values], before)

    def test_error_paths_do_not_leak(self):
        corpus = failing_values() + [[Exploding([1])], ExplodingItems(a=1), [ExplodingLength()]]
        corpus += [[{'k%d' % i: [i] * 3 for i in range(50)}, value] for value in failing_values()]

        def run():
            for value in corpus:
                for version in (1, 7):
                    for header in (None, value):
                        try:
                            SrlEncoder(version).encode(value, header)
                        except Exception:
                            pass

        run()
        gc.collect()
        tracemalloc.start()
        try:
            run()
            gc.collect()
            baseline = tracemalloc.get_traced_memory()[0]
            for _ in range(20):
                run()
            gc.collect()
            growth = tracemalloc.get_traced_memory()[0] - baseline
        finally:
            tracemalloc.stop()
        self.assertLess(growth, 64 * 1024, 'memory grew by {} bytes'.format(growth))

    def test_successful_encodes_do_not_leak(self):
        values = sample_values()

        def run():
            for value in values:
                SrlEncoder(compression='zlib', checksum_key=KEY).encode(value, value)

        run()
        gc.collect()
        tracemalloc.start()
        try:
            run()
            gc.collect()
            baseline = tracemalloc.get_traced_memory()[0]
            for _ in range(20):
                run()
            gc.collect()
            growth = tracemalloc.get_traced_memory()[0] - baseline
        finally:
            tracemalloc.stop()
        self.assertLess(growth, 64 * 1024, 'memory grew by {} bytes'.format(growth))

    def test_large_inputs(self):
        big = [
            list(range(-100000, 100000)),
            {'key%d' % i: i for i in range(50000)},
            [{'id': i, 'name': 'n', 'tags': ['a', 'b']} for i in range(20000)],
            b'\x00\xff' * (4 << 20),
            'λ' * (3 << 20),
        ]
        for value in big:
            for options in (dict(), dict(compression='zlib', checksum_key=KEY)):
                with self.subTest(value=type(value).__name__, options=options):
                    self.assertEqual(self.assertSameOutcome(value, **options)[0], 'ok')
        wire = SrlEncoder(compression='snappy').encode(big)
        self.assertEqual(SrlDecoder(bin_mode_classic=False).decode(wire), big)


if __name__ == '__main__':
    unittest.main()
