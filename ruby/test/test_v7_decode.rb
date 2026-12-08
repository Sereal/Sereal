# encoding: utf-8
require 'test/unit'
require ENV['USE_CURRENT_DIRECTORY'] ? File.absolute_path(File.join(File.dirname(__FILE__),'..','lib','sereal')) : 'sereal'

# Hand-built packets for the protocol 3 to 7 reader rules.
class TestSerealV7Decode < Test::Unit::TestCase
  V7 = '3df3726c07 00'
  # LONG_DOUBLE declaration: x86 extended80, little endian, 16 bytes
  DECL = '3e01 03 01 02 10'

  def srl(hex)
    [hex.delete(' ')].pack('H*')
  end

  def test_portable_floats_are_little_endian
    assert_equal(1.5, Sereal.decode(srl("#{V7} 23 000000000000f83f")))
    assert_equal(1.5, Sereal.decode(srl("#{V7} 22 0000c03f")))
    # binary128 1.5
    assert_equal(1.5, Sereal.decode(srl("#{V7} 38 0000000000000000 000000000080ff3f")))
  end

  def test_declarations
    assert_equal(1, Sereal.decode(srl("#{V7} #{DECL} 01")))
    # a declared LONG_DOUBLE value can not be represented
    assert_raise_message(/LONG_DOUBLE/) { Sereal.decode(srl("#{V7} #{DECL} 24" + '00' * 16)) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 24" + '00' * 16)) }
    # opaque (127) layouts, unknown kinds, duplicates and bad lengths
    assert_raise_message(/unidentified format 127/) { Sereal.decode(srl("#{V7} 3e01 03 01 7f 10 01")) }
    assert_raise_message(/unknown declaration kind 2/) { Sereal.decode(srl("#{V7} 3e01 03 02 02 10 01")) }
    assert_raise_message(/duplicate/) { Sereal.decode(srl("#{V7} #{DECL} #{DECL} 01")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e01 04 01 02 10 00 01")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e01 02 01 02 10 01")) }
    assert_raise(RangeError) { Sereal.decode(srl("#{V7} 3e01 7f 01")) }
  end

  def test_declaration_outside_prefix
    assert_raise_message(/outside the document prefix/) { Sereal.decode(srl("#{V7} 42 01 #{DECL}")) }
    # a tracked declaration is not part of the prefix
    assert_raise_message(/outside the document prefix/) { Sereal.decode(srl("#{V7} be01 03 01 02 10 01")) }
    # DECLARE is new in protocol 7
    assert_raise_message(/DECLARE requires protocol version 7/) do
      Sereal.decode(srl("3df3726c06 00 #{DECL} 01"))
    end
  end

  def test_offsets_skip_the_declaration_prefix
    # body offsets 1-6 hold the declaration, the ARRAYREF is at 7, 'a' at 8
    assert_equal(%w[a a], Sereal.decode(srl("#{V7} #{DECL} 42 6161 2f08")))
    assert_raise(ArgumentError) { Sereal.decode(srl("#{V7} #{DECL} 42 6161 2f01")) }
    assert_raise(ArgumentError) { Sereal.decode(srl("#{V7} #{DECL} 42 01 2901")) }
  end

  def test_tags_require_their_protocol_version
    {
      '3d73726c02 00 39' => /CANONICAL_UNDEF requires protocol version 3/,
      '3df3726c04 00 35' => /YES requires protocol version 5/,
      '3df3726c04 00 34' => /NO requires protocol version 5/,
      '3df3726c04 00 38' + '00' * 16 => /FLOAT_128 requires protocol version 5/,
      '3df3726c05 00 3c05' => /NEG_VARINT requires protocol version 6/,
      '3df3726c05 00 3eff' => /EXTEND requires protocol version 6/,
    }.each do |hex, message|
      assert_raise_message(message) { Sereal.decode(srl(hex)) }
    end
    assert_equal(nil, Sereal.decode(srl('3df3726c03 00 39')))
    assert_equal([true, false], Sereal.decode(srl('3df3726c05 00 42 35 34')))
  end

  def test_neg_varint
    assert_equal(-17, Sereal.decode(srl("#{V7} 3c11")))
    assert_equal(-2**63, Sereal.decode(srl("#{V7} 3c 80808080808080808001")))
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3c00")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3c 81808080808080808001")) }
  end

  def test_reserved_and_extended_tags
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 36")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 37")) }
    assert_equal([nil, 1], Sereal.decode(srl("#{V7} 42 3eff 01")))
    assert_raise_message(/unknown extended tag ID 2/) { Sereal.decode(srl("#{V7} 3e02")) }
  end

  def test_vstrings
    assert_equal("\x01\x02".b, Sereal.decode(srl("#{V7} 3e26 04 76312e32")))
    assert_equal("È", Sereal.decode(srl("#{V7} 3e27 03 323030")))
    # the ID must match the components
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e27 04 76312e32")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e26 03 323030")) }
    # empty spelling, a component that does not start with a digit, a stray character
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e26 00")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e26 03 312e5f")) }
    assert_raise(TypeError) { Sereal.decode(srl("#{V7} 3e26 02 3178")) }
    # a surrogate has no UTF-8 form in a Ruby string
    assert_raise(RangeError) { Sereal.decode(srl("#{V7} 3e27 05 3535323936")) }
    # the spelling must fit in the document
    assert_raise(RangeError) { Sereal.decode(srl("#{V7} 3e26 09 31")) }
  end

  def test_checksum_documents_require_a_key
    assert_raise_message(/keyed checksum/) { Sereal.decode(srl('3df3726c87 00 00 08' + '00' * 8 + '01 01')) }
    assert_raise_message(/keyed checksum/) { Sereal.decode(srl('3df3726ca6 00 00 08' + '00' * 8 + '01 01')) }
    assert_raise(TypeError) { Sereal.decode(srl('3df3726c85 00 01')) }
  end

  def test_magic_belongs_to_its_versions
    assert_raise(TypeError) { Sereal.decode(srl('3df3726c02 00 01')) }
    assert_raise(TypeError) { Sereal.decode(srl('3d73726c03 00 01')) }
    assert_raise_message(/UTF-8 encoded/) { Sereal.decode(srl('3dc3b3726c07 00 01')) }
  end

  def test_uncompressed_size_limit
    assert_equal(1, Sereal.decode(Sereal.encode(1), max_uncompressed_size: 0))
    [Sereal::SNAPPY, Sereal::SNAPPY_INCR, :zlib, :zstd].each do |codec|
      begin
        wire = if codec.is_a?(Integer)
                 Sereal.encode(1, codec)
               else
                 Sereal.encode(1, protocol: 7, compression: codec)
               end
      rescue TypeError => e
        raise unless e.message.include?('built without')
        next
      end
      assert_equal(1, Sereal.decode(wire, max_uncompressed_size: 1))
      assert_raise_message(/exceeds max_uncompressed_size/) { Sereal.decode(wire, max_uncompressed_size: 0) }
      assert_equal(1, Sereal.decode(wire, max_uncompressed_size: nil))
    end
    raw = Sereal.encode(1)
    assert_raise(RangeError) { Sereal.decode(raw, max_uncompressed_size: -1) }
    assert_raise(ArgumentError) { Sereal.decode(raw, max_uncompressed_size: 1.5) }
  end

  def test_zstd_requires_a_single_frame
    begin
      wire = Sereal.encode(1, protocol: 7, compression: :zstd)
    rescue TypeError => e
      raise unless e.message.include?('built without')
      omit(e.message)
    end
    # Append a valid empty Zstd frame within the same Sereal compression frame.
    empty_frame = srl('28b52ffd 20 00 010000')
    wire.setbyte(6, wire.getbyte(6) + empty_frame.bytesize)
    assert_raise_message(/exactly one complete frame/) { Sereal.decode(wire + empty_frame) }
  end

  def test_non_incremental_snappy_rejected_after_version_2
    assert_raise_message(/document type 1/) { Sereal.decode(srl('3df3726c13 00 01')) }
    assert_equal([1, 2, 3], Sereal.decode(Sereal.encode([1, 2, 3], Sereal::SNAPPY)))
  end
end
