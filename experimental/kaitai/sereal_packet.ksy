meta:
  id: sereal_packet
  title: Sereal packet envelope and wire tokens (experimental)
  ks-version: '0.11'
  endian: le
doc: |
  Inspection grammar for Sereal protocols 1 through 7. Raw and zlib bodies
  are exposed as a flat sequence of wire tokens. This does not reconstruct
  objects, validate aggregate arity, resolve offsets, or authenticate checksums.
  Snappy and Zstandard payloads remain compressed bytes. Native LONG_DOUBLE
  is rejected because its size depends on producer ABI or declaration state.
  See README.md for scope, validation, and use with the Kaitai Web IDE.
seq:
  - id: magic_start
    contents: [0x3d]
  - id: magic_s
    type: u1
    valid:
      any-of: [0x73, 0xf3]
  - id: magic_end
    contents: [0x72, 0x6c]
  - id: version_type
    type: u1
    valid:
      expr: >-
        protocol_version >= 1 and protocol_version <= 7 and
        (protocol_version <= 2 ? magic_s == 0x73 : magic_s == 0xf3) and
        encoding <= 4 and (not has_checksum or protocol_version >= 6) and
        (encoding != 1 or protocol_version == 1 or has_checksum) and
        (encoding != 3 or protocol_version >= 3) and
        (encoding != 4 or protocol_version >= 4)
  - id: suffix_length
    type: varint
  - id: suffix
    type: header_suffix(protocol_version)
    size: suffix_length.value
    if: suffix_length.value > 0
  - id: checksum
    type: checksum_header
    if: has_checksum
  - id: payload
    type: encoded_payload(protocol_version, encoding)
    size: 'has_checksum ? checksum.payload_length.value : _io.size - _io.pos'
  - id: trailing_bytes
    size-eos: true
    valid:
      expr: _.size == 0
instances:
  protocol_version:
    value: version_type & 15
  encoding:
    value: (version_type >> 4) & 7
  has_checksum:
    value: (version_type & 128) != 0
types:
  header_suffix:
    params:
      - id: protocol_version
        type: u1
    seq:
      - id: legacy_bytes
        size-eos: true
        if: protocol_version == 1
      - id: flags
        type: u1
        if: protocol_version >= 2
      - id: user_data
        type: token_stream(protocol_version)
        size-eos: true
        if: protocol_version >= 2 and (flags & 1) != 0
      - id: unused_bytes
        size-eos: true
        if: protocol_version >= 2 and (flags & 1) == 0
  checksum_header:
    doc: Framing only; the digest is NOT verified by this grammar.
    seq:
      - id: algorithm
        type: u1
        valid:
          max: 2
      - id: digest_length
        type: varint
        valid:
          expr: '_.value == (algorithm == 0 ? 8 : 16)'
      - id: digest
        size: digest_length.value
      - id: payload_length
        type: varint
  encoded_payload:
    params:
      - id: protocol_version
        type: u1
      - id: encoding
        type: u1
    seq:
      - id: raw_body
        type: token_stream(protocol_version)
        size-eos: true
        if: encoding == 0
      - id: uncompressed_length
        type: varint
        if: encoding == 3
      - id: compressed_length
        type: varint
        if: encoding >= 2
      - id: zlib_body
        size: compressed_length.value
        process: zlib
        type: token_stream(protocol_version)
        if: encoding == 3
      - id: compressed_bytes
        size: 'encoding == 1 ? _io.size - _io.pos : compressed_length.value'
        if: encoding == 1 or encoding == 2 or encoding == 4
      - id: trailing_bytes
        size-eos: true
        valid:
          expr: '_.size == 0 and (encoding != 3 or zlib_body.byte_length == uncompressed_length.value)'
  token_stream:
    params:
      - id: protocol_version
        type: u1
    seq:
      - id: tokens
        type: token(protocol_version, _io.pos)
        repeat: eos
    instances:
      byte_length:
        value: _io.size
  token:
    doc: |
      One tag and its immediate payload. Children of containers and wrappers
      are subsequent tokens, not recursive children. COPY/REFP/ALIAS offsets
      are displayed without following them. Offsets here are zero-based in
      this body substream, not Sereal's version-dependent wire offset base.
    params:
      - id: protocol_version
        type: u1
      - id: start_offset
        type: u8
    seq:
      - id: raw_tag
        type: u1
        valid:
          expr: >-
            tag_id != 36 and tag_id != 54 and tag_id != 55 and tag_id != 61 and
            (tag_id != 56 or protocol_version >= 5) and
            (tag_id != 57 or protocol_version >= 3) and
            ((tag_id != 60 and tag_id != 62) or protocol_version >= 6)
      - id: integer
        type: varint
        if: tag_id == 32 or tag_id == 33 or tag_id == 60
      - id: float_value
        type: f4
        if: tag_id == 34 and protocol_version >= 7
      - id: double_value
        type: f8
        if: tag_id == 35 and protocol_version >= 7
      - id: legacy_float_bytes
        size: 'tag_id == 34 ? 4 : 8'
        if: (tag_id == 34 or tag_id == 35) and protocol_version < 7
      - id: binary128_bytes
        size: 16
        if: tag_id == 56
      - id: length
        type: varint
        if: tag_id == 38 or tag_id == 39
      - id: string_bytes
        size: length.value
        if: tag_id == 38 or tag_id == 39
      - id: offset
        type: varint
        if: tag_id == 41 or tag_id == 45 or tag_id == 46 or tag_id == 47 or tag_id == 51
      - id: count
        type: varint
        if: tag_id == 42 or tag_id == 43
      - id: extension
        type: extension_tag(protocol_version)
        if: tag_id == 62
      - id: short_binary_bytes
        size: tag_id & 31
        if: tag_id >= 96
    instances:
      tag_id:
        value: raw_tag & 127
      tracked:
        value: (raw_tag & 128) != 0
      kind:
        value: tag_id
        enum: tag
      compact_count:
        value: tag_id & 15
        if: tag_id >= 64 and tag_id <= 95
      small_integer:
        value: 'tag_id < 16 ? tag_id : tag_id - 32'
        if: tag_id <= 31
  extension_tag:
    params:
      - id: protocol_version
        type: u1
    seq:
      - id: id
        type: u1
        valid:
          expr: (_ == 1 and protocol_version >= 7) or _ == 38 or _ == 39 or _ == 255
      - id: length
        type: varint
        if: id != 255
      - id: declaration
        type: declaration
        size: length.value
        if: id == 1
      - id: vstring_spelling
        size: length.value
        if: id == 38 or id == 39
  declaration:
    seq:
      - id: kind
        type: varint
      - id: descriptor
        size-eos: true
  varint:
    doc: |
      Bounded unsigned LEB128, up to 64 bits and 10 bytes. The accumulated
      integer is exact in the tested Python target. JavaScript's
      Number representation cannot preserve all values above 2^53 - 1.
    seq:
      - id: groups
        # Arithmetic accumulation follows Kaitai's CC0 vlq_base128_le type.
        # Keeping it here avoids imports when opening this file in the Web IDE.
        type: >-
          varint_group(_index, _index == 0 ? 0 : groups[_index - 1].value,
          _index == 0 ? 1 : (_index == 9 ? 0x8000000000000000 : groups[_index - 1].multiplier * 128))
        repeat: until
        repeat-until: (_.byte & 128) == 0
    instances:
      value:
        value: groups.last.value
  varint_group:
    params:
      - id: index
        type: s4
      - id: previous
        type: u8
      - id: multiplier
        type: u8
    seq:
      - id: byte
        type: u1
        valid:
          expr: index < 9 or _ <= 1
    instances:
      value:
        value: '(previous + (byte & 127) * multiplier).as<u8>'
enums:
  tag:
    32: varint
    33: zigzag
    34: float
    35: double
    36: long_double
    37: undef
    38: binary
    39: str_utf8
    40: refn
    41: refp
    42: hash
    43: array
    44: object
    45: objectv
    46: alias
    47: copy
    48: weaken
    49: regexp
    50: object_freeze
    51: objectv_freeze
    52: 'no'
    53: 'yes'
    56: float_128
    57: canonical_undef
    58: 'false'
    59: 'true'
    60: neg_varint
    62: extend
    63: pad
