#!/usr/bin/env python3
"""Inspect a trusted Sereal packet with the generated Kaitai Python parser."""

import argparse
import json
from pathlib import Path

from sereal_packet import SerealPacket


def token_details(token):
    record = {
        "offset": token.start_offset,
        "tag": token.tag_id,
        "kind": getattr(token.kind, "name", str(token.kind)),
        "tracked": token.tracked,
    }
    if token.tag_id <= 31:
        record["kind"] = "small_integer"
    elif 64 <= token.tag_id <= 79:
        record["kind"] = "arrayref"
    elif 80 <= token.tag_id <= 95:
        record["kind"] = "hashref"
    elif token.tag_id >= 96:
        record["kind"] = "short_binary"
    if token.tag_id < 32:
        record["integer"] = token.small_integer
    for name in ("integer", "offset", "count"):
        if hasattr(token, name):
            # Strings retain uint64 precision when JSON is viewed in JavaScript.
            record["wire_" + name] = str(getattr(token, name).value)
    for name in ("float_value", "double_value", "compact_count"):
        value = getattr(token, name, None)
        if value is not None:
            # Also represent NaN and infinities without nonstandard JSON numbers.
            record[name] = str(value) if isinstance(value, float) else value
    for name in ("string_bytes", "short_binary_bytes", "legacy_float_bytes", "binary128_bytes"):
        if hasattr(token, name):
            data = getattr(token, name)
            record[name] = {"length": len(data), "hex_prefix": data[:32].hex()}
    if hasattr(token, "extension"):
        extension = token.extension
        record["extension_id"] = extension.id
        if hasattr(extension, "declaration"):
            record["declaration"] = {
                "kind": extension.declaration.kind.value,
                "descriptor_hex": extension.declaration.descriptor.hex(),
            }
        if hasattr(extension, "vstring_spelling"):
            record["vstring_spelling"] = extension.vstring_spelling.decode("utf-8")
    return record


def packet_details(packet):
    payload = packet.payload
    result = {
        "protocol_version": packet.protocol_version,
        "encoding": packet.encoding,
        "has_checksum": packet.has_checksum,
        "checksum_verified": False,
    }
    if packet.has_checksum:
        result["checksum"] = {
            "algorithm": packet.checksum.algorithm,
            "digest_hex": packet.checksum.digest.hex(),
            "payload_length": packet.checksum.payload_length.value,
        }
    if packet.suffix_length.value:
        suffix = packet.suffix
        if hasattr(suffix, "user_data"):
            result["header_tokens"] = [token_details(t) for t in suffix.user_data.tokens]
    body = getattr(payload, "raw_body", None) or getattr(payload, "zlib_body", None)
    if body is not None:
        result["body_tokens"] = [token_details(t) for t in body.tokens]
    else:
        result["compressed_body"] = {
            "length": len(payload.compressed_bytes),
            "hex_prefix": payload.compressed_bytes[:32].hex(),
        }
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("packet", help="path to a trusted packet or generated fixture")
    arguments = parser.parse_args()
    packet = SerealPacket.from_bytes(Path(arguments.packet).read_bytes())
    print(json.dumps(packet_details(packet), indent=2))


if __name__ == "__main__":
    main()
