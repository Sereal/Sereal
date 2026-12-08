import os
import re
import subprocess
import unittest

from sereal import decoder as decoder_module
from sereal.checksum import digest, prepare_checksum_key
from sereal.decoder import Float128, PerlObject, PerlReference, PerlRegexp, SrlDecoder, VString
from sereal.encoder import SrlEncoder
from sereal.exception import SrlError
from sereal.tests._impl import both_implementations


@both_implementations
class TestProtocol(unittest.TestCase):
    def test_roundtrip_every_version(self):
        for version in range(1, 8):
            codecs = ['raw', 'zlib'] if version >= 3 else ['raw']
            for codec in codecs:
                with self.subTest(version=version, codec=codec):
                    shared = ['λ', True, 2**64 - 1, -(2**63), b'\xff', 0.5]
                    value = {'left': shared, 'right': shared}
                    value['self'] = value
                    packet = SrlEncoder(version, codec).encode(value)
                    self.assertEqual(packet[4] & 15, version)
                    decoded = SrlDecoder(bin_mode_classic=False).decode(packet)
                    self.assertEqual(decoded['left'], shared)
                    self.assertIs(decoded['left'], decoded['right'])
                    self.assertIs(decoded, decoded['self'])

    def test_v1_copy_uses_document_offset(self):
        packet = bytes.fromhex('3d73726c01004261612f07')
        self.assertEqual(SrlDecoder().decode(packet), ['a', 'a'])

    def test_repeated_hash_keys_use_copy(self):
        rows = [{'id': n, 'name': 'x', b'raw': n} for n in range(3)]
        for version in range(1, 8):
            packet = SrlEncoder(protocol_version=version).encode(rows)
            # Each key is written once; the later rows COPY it.
            self.assertEqual(packet.count(b'name'), 1, version)
            self.assertEqual(packet.count(b'raw'), 1, version)
            self.assertEqual(SrlDecoder(bin_mode_classic=False).decode(packet), rows)
        # A COPY is used only when it is shorter than the key itself: a
        # one-byte binary key costs two bytes, as its COPY would.
        packet = SrlEncoder().encode([{b'a': 1}, {b'a': 2}])
        self.assertEqual(packet.count(b'\x61a'), 2)  # SHORT_BINARY_1 'a', twice

    def test_portable_v7_scalars(self):
        float128 = Float128(bytes(range(16)))
        vstring = VString('v65.955', 'Aλ')
        values = [False, True, float128, vstring, -67]
        packet = SrlEncoder().encode(values)
        self.assertEqual(SrlDecoder().decode(packet), values)

    def test_declaration_does_not_change_offsets(self):
        packet = bytes.fromhex('3df3726c07003e01030102104261612f08')
        self.assertEqual(SrlDecoder().decode(packet), ['a', 'a'])

    def test_unsupported_version_and_features(self):
        cases = (
            ('3df3726c080001', 'unsupported protocol version'),
            ('3df3726c870001', 'keyed checksum'),
            ('3df3726c05003c43', 'NEG_VARINT requires'),
            ('3df3726c07003c00', 'magnitude out of range'),
            ('3df3726c070024', 'native LONG_DOUBLE'),
        )
        for hex_packet, error in cases:
            with self.subTest(hex_packet=hex_packet), self.assertRaisesRegex(SrlError, error):
                SrlDecoder().decode(bytes.fromhex(hex_packet))

    def test_siphash_reference_vector(self):
        self.assertEqual(digest(bytes(range(16)), 0, b''), bytes.fromhex('310e0edd47db6f72'))

    def test_keyed_checksum_roundtrip(self):
        key = prepare_checksum_key(b'sereal test')
        for version in (6, 7):
            for checksum_type in range(3):
                for codec in ('raw', 'zlib'):
                    with self.subTest(version=version, checksum_type=checksum_type, codec=codec):
                        wire = SrlEncoder(version, codec, checksum_key=key, checksum_type=checksum_type).encode(
                            ['checksummed data', -67])
                        decoder = SrlDecoder(checksum_key=key, require_checksum=True)
                        self.assertEqual(decoder.decode(wire), ['checksummed data', -67])
                        with self.assertRaisesRegex(SrlError, 'checksum verification failed'):
                            decoder.decode(wire[:-1] + bytes([wire[-1] ^ 1]))
                        with self.assertRaisesRegex(SrlError, 'payload length mismatch'):
                            decoder.decode(wire + b'\x00')

    def test_checksum_can_be_required(self):
        key = bytes(16)
        with self.assertRaisesRegex(SrlError, 'keyed checksum is required'):
            SrlDecoder(checksum_key=key, require_checksum=True).decode(SrlEncoder().encode(1))

    def test_require_checksum_policy_names_and_strength(self):
        key = bytes(16)
        unsigned = SrlEncoder().encode(1)
        policies = (
            (1, ('require', 'require_key', 'require-key', 'require_v1', 'require-v1')),
            (2, ('require_v2', 'require-v2')),
            (3, ('require_v3', 'require-v3')),
        )
        for minimum, names in policies:
            for name in names:
                with self.subTest(name=name):
                    for constructor in (SrlEncoder, SrlDecoder):
                        with self.assertRaisesRegex(ValueError, 'requires a checksum_key'):
                            constructor(checksum_policy=name)
                    options = dict(checksum_key=key, checksum_policy=name)
                    decoder = SrlDecoder(**options)
                    with self.assertRaisesRegex(SrlError, 'keyed checksum is required'):
                        decoder.decode(unsigned)
                    for mode in (1, 2, 3):
                        if mode < minimum:
                            with self.assertRaisesRegex(ValueError, 'requires checksum mode'):
                                SrlEncoder(checksum_type=mode - 1, **options)
                            wire = SrlEncoder(checksum_key=key, checksum_type=mode - 1).encode(1)
                            with self.assertRaisesRegex(SrlError, 'requires checksum mode'):
                                decoder.decode(wire)
                        else:
                            wire = SrlEncoder(checksum_type=mode - 1, **options).encode(1)
                            self.assertEqual(decoder.decode(wire), 1)

    def test_optional_checksum_policies(self):
        key = bytes(16)
        wrong_key = bytes(range(16))
        unsigned = SrlEncoder().encode(7)
        signed = SrlEncoder(checksum_key=key).encode(7)
        unknown_type = signed[:6] + b'\x03' + signed[7:]
        for name in ('die', 'allow_unsigned', 'allow-unsigned', 'verify-if-available',
                     'verify_if_available', 'verify-if_available', 'verify_if-available'):
            with self.subTest(name=name):
                self.assertEqual(SrlEncoder(checksum_key=key, checksum_policy=name).encode(7), signed)
                self.assertEqual(SrlDecoder(checksum_policy=name).decode(unsigned), 7)
                decoder = SrlDecoder(checksum_key=key, checksum_policy=name)
                self.assertEqual(decoder.decode(signed), 7)
                with self.assertRaisesRegex(SrlError, 'checksum verification failed'):
                    SrlDecoder(checksum_policy=name, checksum_key=wrong_key).decode(signed)
                if name.startswith('verify'):
                    with self.assertWarnsRegex(UserWarning, 'without authentication'):
                        self.assertEqual(SrlDecoder(checksum_policy=name).decode(signed), 7)
                    with self.assertWarnsRegex(UserWarning, 'unsupported checksum type'):
                        self.assertEqual(decoder.decode(unknown_type), 7)
                else:
                    with self.assertRaisesRegex(SrlError, 'requires a checksum_key'):
                        SrlDecoder(checksum_policy=name).decode(signed)
                    with self.assertRaisesRegex(SrlError, 'unsupported checksum type'):
                        decoder.decode(unknown_type)

    def test_ignore_checksum_policies(self):
        key = bytes(16)
        for name in ('ignore', 'ignore-warn', 'ignore_warn'):
            with self.subTest(name=name):
                wire = SrlEncoder(checksum_key=key, checksum_policy=name).encode(7)
                self.assertEqual(SrlDecoder(checksum_key=key, require_checksum=True).decode(wire), 7)
                decoder = SrlDecoder(checksum_key=bytes(range(16)), checksum_policy=name)
                if name == 'ignore':
                    self.assertEqual(decoder.decode(wire), 7)
                else:
                    with self.assertWarnsRegex(UserWarning, 'ignoring checksum'):
                        self.assertEqual(decoder.decode(wire), 7)
                with self.assertRaisesRegex(SrlError, 'payload length mismatch'):
                    decoder.decode(wire[:-1])

    def test_require_checksum_with_policy(self):
        key = bytes(16)
        unsigned = SrlEncoder().encode(1)
        for name in ('allow-unsigned', 'verify-if_available'):
            decoder = SrlDecoder(checksum_key=key, require_checksum=True, checksum_policy=name)
            with self.subTest(name=name), self.assertRaisesRegex(SrlError, 'keyed checksum is required'):
                decoder.decode(unsigned)
        decoder = SrlDecoder(checksum_key=key, require_checksum=True, checksum_policy='require-v3')
        with self.assertRaisesRegex(SrlError, 'requires checksum mode v3'):
            decoder.decode(SrlEncoder(checksum_key=key, checksum_type=1).encode(1))
        for name in ('ignore', 'ignore-warn', 'ignore_warn'):
            with self.subTest(name=name), self.assertRaisesRegex(ValueError, 'require_checksum conflicts'):
                SrlDecoder(checksum_key=key, require_checksum=True, checksum_policy=name)
        for constructor in (SrlDecoder, SrlEncoder):
            with self.assertRaisesRegex(ValueError, 'unknown checksum_policy'):
                constructor(checksum_policy='require--v2')

    def test_header_graph_is_independent_of_body(self):
        graph = ['abc' * 100]
        graph.append(graph)
        for version in range(2, 8):
            wire = SrlEncoder(version).encode(graph, graph)
            metadata, body = SrlDecoder().decode_with_header(wire)
            self.assertEqual(metadata[0], graph[0])
            self.assertIs(metadata, metadata[1])
            self.assertIs(body, body[1])
            self.assertIsNot(metadata, body)
        self.assertEqual(SrlDecoder().decode_with_header(SrlEncoder(1).encode(1)), (None, 1))
        with self.assertRaisesRegex(SrlError, 'header user data'):
            SrlEncoder(1).encode(1, graph)

    def test_header_authentication_precedes_object_factory(self):
        calls = []
        key = bytes(16)
        wire = SrlEncoder(checksum_key=key).encode(7, PerlObject('Envelope', {}))
        decoder = SrlDecoder(lambda **fields: calls.append(fields), checksum_key=key)
        self.assertEqual(decoder.decode(wire), 7)
        with self.assertRaisesRegex(SrlError, 'checksum verification failed'):
            decoder.decode_with_header(wire.replace(b'Envelope', b'envelope'))
        self.assertEqual(calls, [])
        self.assertEqual(decoder.decode_with_header(wire), (None, 7))
        self.assertEqual(calls, [dict(classname='Envelope', data={})])

    def test_object_identity_and_regexp_modifiers(self):
        obj = PerlObject('Box', {})
        obj.data['self'] = obj
        pattern = PerlRegexp(b'example', b'aaxxn')
        wire = SrlEncoder().encode([obj, obj, pattern])
        first, second, result = SrlDecoder(object_factory=PerlObject, bin_mode_classic=False,
                                           preserve_regexps=True).decode(wire)
        self.assertEqual(first.classname, 'Box')
        self.assertIs(first, second)
        self.assertIs(first, first.data['self'])
        self.assertEqual(result, pattern)
        for native in (re.compile('example', re.I | re.S), re.compile(b'example', re.A)):
            self.assertEqual(SrlDecoder(bin_mode_classic=False).decode(SrlEncoder().encode(native)), native)

    def test_explicit_scalar_references(self):
        ref = PerlReference(19)
        data = [ref, ref, PerlReference(ref)]
        for version in range(1, 8):
            wire = SrlEncoder(version).encode(data)
            result = SrlDecoder(preserve_references=True).decode(wire)
            self.assertIs(result[0], result[1])
            self.assertIs(result[2].value, result[0])
            self.assertEqual(result[0].value, 19)
            self.assertEqual(SrlDecoder().decode(wire), [19, 19, 19])

    @unittest.skipUnless(os.environ.get('SEREAL_PERL'), 'set SEREAL_PERL to a Perl with Sereal installed')
    def test_perl_interoperability(self):
        perl = os.environ['SEREAL_PERL']
        key = prepare_checksum_key(b'python interop', b'sereal')
        perl_encode = '''
            my ($version, $compression, $type) = @ARGV;
            my %options = (protocol_version => $version, compress => $compression, compress_threshold => 0);
            if ($type >= 0) {
                $options{checksum_mode} = $type + 1;
                $options{checksum_key} = Sereal::Encoder::prepare_checksum_key("python interop", "sereal");
            }
            my $shared = [chr(955), -67];
            my $root = [$shared, $shared, "a" x 400];
            push @$root, $root;
            binmode STDOUT;
            my $encoder = Sereal::Encoder->new(\\%options);
            print $version == 1 ? $encoder->encode($root) : $encoder->encode($root, [$shared, $shared]);
        '''
        perl_decode = '''
            my %options = (checksum_key => Sereal::Decoder::prepare_checksum_key("python interop", "sereal"));
            $options{checksum_policy} = "require_key" if $ARGV[0];
            binmode STDIN;
            local $/;
            my ($metadata, $value) = @{Sereal::Decoder->new(\\%options)->decode_with_header(<STDIN>)};
            if ($ARGV[1] > 1) {
                die "metadata references changed" unless $metadata->[0] == $metadata->[1]
                    && $metadata->[0] != $value->[0] && $metadata->[0][0] eq chr(955);
            }
            die "round trip changed values or references" unless $value->[0][0] eq chr(955)
                && $value->[0][1] == -67 && length($value->[2]) == 400
                && $value->[0] == $value->[1] && $value == $value->[3];
        '''
        for version in range(1, 8):
            codecs = [(0, 'raw')]
            if decoder_module._snappy is not None:
                codecs.append((1, 'snappy'))
            if version >= 3:
                codecs.append((2, 'zlib'))
            if version >= 4 and (decoder_module._stdlib_zstd is not None or decoder_module._zstandard is not None):
                codecs.append((3, 'zstd'))
            types = (-1, 0, 1, 2) if version >= 6 else (-1,)
            for perl_codec, codec in codecs:
                for checksum_type in types:
                    with self.subTest(version=version, codec=codec, checksum_type=checksum_type):
                        wire = subprocess.check_output([perl, '-MSereal::Encoder', '-e', perl_encode,
                                                        str(version), str(perl_codec), str(checksum_type)])
                        signed = checksum_type >= 0
                        metadata, value = SrlDecoder(checksum_key=key, require_checksum=signed).decode_with_header(wire)
                        if version > 1:
                            self.assertIs(metadata[0], metadata[1])
                            self.assertIsNot(metadata[0], value[0])
                            self.assertEqual(metadata[0], value[0])
                        self.assertEqual(value[0], ['λ', -67])
                        self.assertEqual(len(value[2]), 400)
                        self.assertIs(value[0], value[1])
                        self.assertIs(value, value[3])
                        writer = SrlEncoder(version, codec, checksum_key=key if signed else None,
                                           checksum_type=max(checksum_type, 0))
                        subprocess.run([perl, '-MSereal::Decoder', '-e', perl_decode, str(int(signed)), str(version)],
                                       input=writer.encode(value, metadata), check=True)

    @unittest.skipUnless(os.environ.get('SEREAL_PERL'), 'set SEREAL_PERL to a Perl with Sereal installed')
    def test_perl_objects_and_regexps(self):
        perl = os.environ['SEREAL_PERL']
        source = '''
            package Ice;
            sub FREEZE { return ('frozen', 42) }
            package main;
            my $box = bless {}, 'Box';
            $box->{self} = $box;
            my $ice = bless {}, 'Ice';
            my $number = 123;
            my $scalar_array = [];
            binmode STDOUT;
            print Sereal::Encoder->new({freeze_callbacks => 1})->encode(
                [$box, $box, qr/xy/aanxx, $ice, \\$number, \\$number, bless(\\$scalar_array, 'ScalarBox')]);
        '''
        check = '''
            package Ice;
            sub THAW { my ($class, $format, @parts) = @_; return bless [@parts], $class }
            package main;
            binmode STDIN;
            local $/;
            my ($box, $shared, $re, $ice, $num, $num2, $scalar) = @{Sereal::Decoder->new->decode(<STDIN>)};
            die 'object' unless ref($box) eq 'Box' && $box == $shared && $box->{self} == $box;
            my ($pattern, $flags) = re::regexp_pattern($re);
            die 'regexp' unless $pattern eq 'xy' && $flags eq (re::regexp_pattern(qr/xy/aanxx))[1];
            die 'frozen object' unless ref($ice) eq 'Ice' && "@$ice" eq 'frozen 42';
            die 'scalar reference' unless ref($num) eq 'SCALAR' && $$num == 123 && $num == $num2;
            die 'blessed scalar' unless ref($scalar) eq 'ScalarBox' && ref($$scalar) eq 'ARRAY';
        '''
        wire = subprocess.check_output([perl, '-MSereal::Encoder', '-e', source])
        value = SrlDecoder(object_factory=PerlObject, preserve_regexps=True, preserve_references=True,
                           bin_mode_classic=False).decode(wire)
        self.assertIs(value[0], value[1])
        self.assertIs(value[0], value[0].data[b'self'])
        self.assertTrue(value[3].frozen)
        subprocess.run([perl, '-MSereal::Decoder', '-Mre', '-e', check], input=SrlEncoder().encode(value), check=True)
