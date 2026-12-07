require 'test/unit'
require 'tempfile'
require 'open3'
require 'sereal'

class TestSerealChecksum < Test::Unit::TestCase
  KEY = '0123456789abcdef'
  CODECS = { 8 => :raw, 9 => Sereal::SNAPPY, 10 => :snappy, 11 => :zlib, 12 => :zstd }

  # Perl 7.011 encoded 42 with {info => 'metadata'} as the header suffix.
  def test_perl_packets_with_metadata
    tags = [
      %w[cfd2b53277a53e76 d9f0e2efe26549b4a4716a505b9c1294 4a75c132da1c68648a41a26459ec2dae],
      %w[a5d17707b109ecf5 b3e222d4e711211d9b4f25c8acb29c5d 6436c3dfb2d9cee5d8292e99de6be6c1]
    ]
    tags.each_with_index do |row, i|
      row.each_with_index do |tag, type|
        wire = ["3df3726c8#{6+i}10015164696e666f686d65746164617461"].pack('H*')
        wire << [type, tag.size / 2].pack('CC') << [tag + '02202a'].pack('H*')
        assert_equal(42, Sereal.decode(wire, checksum_key: KEY, require_checksum: true))
        wire.setbyte(21, 'z'.ord)
        assert_raise_message(/checksum verification failed/) { Sereal.decode(wire, checksum_key: KEY) }
      end
    end
  end

  def test_key_preparation_matches_perl
    assert_equal('37836edd9413d706d1067ef2e57a180f', Sereal.prepare_checksum_key.unpack1('H*'))
    assert_equal('5cb12559094f6ee35bfd8f694349fd6c', Sereal.prepare_checksum_key("he\0llo").unpack1('H*'))
    assert_equal('5c5550562199e585944aeb472456bbaf', Sereal.prepare_checksum_key("he\0llo", 'salt').unpack1('H*'))
  end

  def test_policy
    signed = Sereal.encode('test', protocol: 7, checksum_key: KEY)
    assert_equal(2, signed.getbyte(6))
    assert_raise_message(/requires a checksum_key/) { Sereal.decode(signed) }
    assert_raise_message(/verification failed/) { Sereal.decode(signed, checksum_key: 'x' * 16) }
    assert_raise(ArgumentError) { Sereal.decode(signed, checksum_key: 'short') }
    assert_raise(ArgumentError) { Sereal.decode(signed, require_checksum: true) }
    assert_raise(ArgumentError) { Sereal.encode(1, checksum_key: KEY) }
    assert_raise(ArgumentError) { Sereal.encode(1, protocol: 7, checksum_type: 1) }
    assert_raise(ArgumentError) { Sereal.encode(1, protocol: 7, checksum_type: 3, checksum_key: KEY) }
    plain = Sereal.encode(1)
    assert_equal(1, Sereal.decode(plain, checksum_key: KEY))
    assert_raise_message(/checksum is required/) { Sereal.decode(plain, checksum_key: KEY, require_checksum: true) }
  end

  def test_packet_boundaries_and_streams
    packets = CODECS.map { |_, codec| packet(codec, 2, 'x' * 12_345) }.compact
    stream = packets.join
    assert_raise_message(/data follows/) { Sereal.decode(stream, checksum_key: KEY) }
    options = {checksum_key: KEY, require_checksum: true}
    expected = ['x' * 12_345] * packets.size
    values = []
    Sereal.decode(stream, options) { |value| values << value }
    assert_equal(expected, values)
    Tempfile.create('sereal-stream') do |f|
      f.binmode
      f.write(stream)
      f.rewind
      values.clear
      Sereal.decode(f, options) { |value| values << value }
      assert_equal(expected, values)
    end
    damaged = packets.last.dup
    damaged.setbyte(-1, damaged.getbyte(-1) ^ 1)
    values.clear
    assert_raise_message(/verification failed/) do
      Sereal.decode(packets.first + damaged, options) { |value| values << value }
    end
    assert_equal(expected.take(1), values)
  end

  def test_perl_verifies_all_ruby_packet_types
    perl = ENV['SEREAL_PERL']
    omit('set SEREAL_PERL to a Perl with Sereal installed') unless perl
    shared = ['hello', -67]
    data = [shared, shared, 'abc' * 100]
    verify = <<~'PERL'
      binmode STDIN;
      local $/;
      my $data = Sereal::Decoder->new({
          checksum_key => '0123456789abcdef', checksum_policy => 'require_key',
      })->decode(<STDIN>);
      die "value mismatch" unless $data->[0] == $data->[1] && $data->[0][0] eq 'hello'
          && $data->[0][1] == -67 && $data->[2] eq ('abc' x 100);
    PERL
    CODECS.each do |wire_type, codec|
      (0..2).each do |type|
        encoded = packet(codec, type, data)
        next unless encoded
        assert_equal(wire_type, encoded.getbyte(4) >> 4)
        assert_equal(type, encoded.getbyte(6))
        decoded = Sereal.decode(encoded, checksum_key: KEY)
        assert_equal(data, decoded)
        assert_same(decoded.first, decoded[1])
        _, err, status = Open3.capture3(perl, '-MSereal::Decoder', '-e', verify, stdin_data: encoded, binmode: true)
        assert(status.success?, err)
      end
    end
  end

  private

  def packet(codec, checksum_type, value)
    options = {protocol: 7, checksum_key: KEY, checksum_type: checksum_type}
    flags = Sereal::REF
    if codec == Sereal::SNAPPY
      flags |= Sereal::SNAPPY
    else
      options[:compression] = codec
    end
    Sereal.encode(value, flags, options)
  rescue TypeError => e
    raise unless e.message.include?('built without')
    nil
  end
end
