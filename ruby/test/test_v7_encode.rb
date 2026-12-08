# encoding: utf-8
require 'test/unit'
require 'open3'
require 'sereal'

class TestSerealV7Encode < Test::Unit::TestCase
  def test_protocol_selection
    assert_equal("=srl\x02\x00\x01".b, Sereal.encode(1))
    assert_equal(Sereal.encode(1), Sereal.encode(1, protocol: 2))
    assert_equal("=\xF3rl\x07\x00\x01".b, Sereal.encode(1, protocol: 7))
    assert_raise(ArgumentError) { Sereal.encode(1, protocol: 6) }
    assert_raise(ArgumentError) { Sereal.encode(1, Sereal::SNAPPY, protocol: 7) }
  end

  def test_portable_values_and_compression
    data = { 'text' => 'λ', 'raw' => "\xFF".b, 'array' => (0...20).to_a,
             'integers' => [-67, -(2**63), 2**64 - 1], 'double' => 0.5 }
    [Sereal::RAW, Sereal::SNAPPY_INCR].each do |compression|
      wire = Sereal.encode(data, compression, protocol: 7)
      assert_equal(data, Sereal.decode(wire))
    end
    assert_equal("\x23\x00\x00\x00\x00\x00\x00\xe0\x3f".b, Sereal.encode(0.5, protocol: 7).byteslice(6..-1))
    assert_equal("\x3c\x43".b, Sereal.encode(-67, protocol: 7).byteslice(6..-1))
  end

  def test_text_and_bytes_keep_their_types
    text = 'hello'
    binary = text.b
    values = [text, binary, text.dup, binary.dup, :hello, 'é'.encode('ISO-8859-1')]
    wire = Sereal.encode(values, Sereal::COPY, protocol: 7)
    decoded = Sereal.decode(wire)
    assert_equal(['hello', 'hello', 'hello', 'hello', 'hello', 'é'], decoded)
    assert_equal([Encoding::UTF_8, Encoding::BINARY] * 2 + [Encoding::UTF_8] * 2, decoded.map(&:encoding))
    assert_raise(EncodingError) { Sereal.encode("\xff".b.force_encoding('UTF-8'), protocol: 7) }
  end

  def test_references_track_the_referent
    shared = [1]
    value = { 'shared' => [shared, shared] }
    value['cycle'] = value
    decoded = Sereal.decode(Sereal.encode(value, Sereal::REF | Sereal::COPY, protocol: 7))
    assert_same(decoded['shared'][0], decoded['shared'][1])
    assert_same(decoded, decoded['cycle'])
    assert_raise(TypeError) { Sereal.encode({ 1 => 'value' }, protocol: 7) }
  end

  def test_zlib_v7
    assert_compression(:zlib, 3)
  end

  def test_zstd_v7
    assert_compression(:zstd, 4)
  end

  def test_perl_reads_v7_output
    perl = ENV['SEREAL_PERL']
    omit('set SEREAL_PERL to a Perl with Sereal installed') unless perl

    check = <<~'PERL'
      binmode STDIN;
      local $/;
      my $value = Sereal::Decoder::decode_sereal(<STDIN>);
      die "round trip changed values or references" unless $value->{data}[0][1] == -67
          && $value->{data}[0][0] eq chr(955) && $value->{data}[0] == $value->{data}[1]
          && $value == $value->{cycle} && uc(unpack("H*", $value->{raw})) eq "FF"
          && $value->{float} == 0.5 && $value->{large}[19] == 19;
    PERL
    shared = ['λ', -67]
    data = { 'data' => [shared, shared], 'raw' => "\xFF".b, 'float' => 0.5, 'large' => (0...20).to_a }
    data['cycle'] = data
    [:raw, :snappy, :zlib, :zstd].each do |compression|
      begin
        wire = Sereal.encode(data, Sereal::REF, protocol: 7, compression: compression)
      rescue TypeError => e
        raise unless e.message.include?('built without')
        next
      end
      _, error, status = Open3.capture3(perl, '-MSereal::Decoder', '-e', check, stdin_data: wire, binmode: true)
      assert(status.success?, error)
    end
  end

  private

  def assert_compression(codec, type)
    value = ['λ' * 1024, -67, 0.5]
    wire = Sereal.encode(value, protocol: 7, compression: codec)
    assert_equal(type, wire.getbyte(4) >> 4)
    assert_equal(value, Sereal.decode(wire))
  rescue TypeError => e
    raise unless e.message.include?('built without')
    omit(e.message)
  end
end
