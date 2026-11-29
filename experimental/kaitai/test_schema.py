#!/usr/bin/env python3
"""Check the compiled schema against Perl-generated packets and stored corpus."""

import argparse
import collections
import json
import struct
import unittest
import zlib
from pathlib import Path

from kaitaistruct import ValidationFailedError
from sereal_packet import SerealPacket
from inspect_packet import packet_details


HEADER = bytes.fromhex("3df3726c0700")


class SchemaTests(unittest.TestCase):
    fixture_root = None

    def test_real_packets(self):
        cases = json.loads((self.fixture_root / "manifest.json").read_text())
        self.assertGreater(len(cases), 7000)
        counts = collections.Counter()
        for case in cases:
            with self.subTest(source=case["source"], name=case["name"]):
                packet = SerealPacket.from_bytes((self.fixture_root / case["file"]).read_bytes())
                counts[(packet.protocol_version, packet.encoding, packet.has_checksum)] += 1
                # Exercise lazy accessors and the inspection output as well as reads.
                json.dumps(packet_details(packet), allow_nan=False)
                if case["name"] == "uint64 maximum":
                    self.assertEqual(packet.payload.raw_body.tokens[0].integer.value, 2**64 - 1)
                if case["name"] == "user header":
                    self.assertTrue(packet.suffix.user_data.tokens)
                if case["name"] == "v-string reference":
                    self.assertTrue(any(t.tag_id == 62 for t in packet.payload.raw_body.tokens))
                if case["name"] == "v7 declaration":
                    declaration = packet.payload.raw_body.tokens[0].extension.declaration
                    self.assertEqual(declaration.kind.value, 1)
                    self.assertEqual(declaration.descriptor, b"\x01\x10")
        self.assertEqual({version for version, _, _ in counts}, set(range(1, 8)))
        self.assertEqual({encoding for _, encoding, _ in counts}, {0, 2, 3, 4})
        self.assertTrue(any(protected for _, _, protected in counts))
        print(f"Parsed and inspected {len(cases)} fixtures across {len(counts)} framing combinations")

    def test_scalars_offsets_and_tracking(self):
        # A token view can display a reference without dereferencing the cycle.
        packet = SerealPacket.from_bytes(HEADER + bytes.fromhex("c1290123000000000000f83f"))
        tokens = packet.payload.raw_body.tokens
        self.assertEqual([t.start_offset for t in tokens], [0, 1, 3])
        self.assertTrue(tokens[0].tracked)
        self.assertEqual(tokens[0].compact_count, 1)
        self.assertEqual(tokens[1].offset.value, 1)
        self.assertEqual(tokens[2].double_value, 1.5)

    def test_legacy_float_bytes_are_not_given_a_guessed_endian(self):
        packet = SerealPacket.from_bytes(bytes.fromhex("3d73726c010022") + struct.pack(">f", 1.5))
        self.assertEqual(packet.payload.raw_body.tokens[0].legacy_float_bytes, struct.pack(">f", 1.5))

    def test_nonincremental_snappy_framing(self):
        packet = SerealPacket.from_bytes(bytes.fromhex("3d73726c1100") + b"opaque")
        self.assertEqual(packet.encoding, 1)
        self.assertEqual(packet.payload.compressed_bytes, b"opaque")

    def test_malformed_framing(self):
        packets = {
            "bad magic": b"nope\x07\x00\x00",
            "old magic with v7": b"=srl\x07\x00\x00",
            "future protocol": bytes.fromhex("3df3726c080000"),
            "reserved encoding": bytes.fromhex("3df3726c570000"),
            "v2 zlib": bytes.fromhex("3d73726c320000"),
            "v5 checksum": bytes.fromhex("3df3726c8500"),
            "truncated suffix": HEADER[:-1] + b"\x7f",
            "truncated binary": HEADER + b"\x26\x05ab",
            "unknown extension": HEADER + b"\x3e\x02",
            "native long double needs state": HEADER + b"\x24" + bytes(16),
            "reserved tag": HEADER + b"\x36",
            "overflowing uint64": HEADER + b"\x20" + b"\xff" * 9 + b"\x02",
            "unterminated varint": HEADER + b"\x20" + b"\x80" * 10,
            "bad checksum length": bytes.fromhex("3df3726c87000007") + bytes(7) + b"\x01\x00",
            "checksum payload trailing bytes": bytes.fromhex("3df3726c87000008") + bytes(8) + b"\x01\x00\x00",
        }
        for name, data in packets.items():
            with self.subTest(name=name), self.assertRaises((ValidationFailedError, EOFError)):
                SerealPacket.from_bytes(data)

    def test_zlib_declared_length(self):
        compressed = zlib.compress(b"\x00")
        frame = bytes.fromhex("3df3726c3700")
        frame += bytes([2, len(compressed)]) + compressed
        with self.assertRaises(ValidationFailedError):
            SerealPacket.from_bytes(frame)

    def test_inspection_is_not_semantic_validation(self):
        # A two-element array with only one child is structurally invalid.
        # A flat token view intentionally does not validate container arity.
        packet = SerealPacket.from_bytes(HEADER + b"\x42\x01")
        self.assertEqual(len(packet.payload.raw_body.tokens), 2)
        # This grammar exposes offsets, without checking their targets.
        packet = SerealPacket.from_bytes(HEADER + b"\x2f\x7f")
        self.assertEqual(packet.payload.raw_body.tokens[0].offset.value, 127)
        # A correctly framed checksum is not proof of authenticity.
        packet = SerealPacket.from_bytes(bytes.fromhex("3df3726c87000008") + bytes(8) + b"\x01\x00")
        self.assertFalse(packet_details(packet)["checksum_verified"])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixtures", type=Path)
    arguments = parser.parse_args()
    SchemaTests.fixture_root = arguments.fixtures
    unittest.main(argv=[__file__], verbosity=2)
