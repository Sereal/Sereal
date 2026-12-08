require 'test/unit'
require 'tempfile'
require 'open3'
require 'stringio'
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

  def test_optional_checksum_policies
    plain = Sereal.encode('test')
    signed = Sereal.encode('test', protocol: 7, checksum_key: KEY)
    wrong = 'x' * 16
    [:die, :allow_unsigned, 'allow-unsigned'].each do |policy|
      assert_equal(plain, Sereal.encode('test', checksum_policy: policy))
      assert_equal('test', Sereal.decode(plain, checksum_policy: policy))
      assert_raise_message(/requires a checksum_key/) { Sereal.decode(signed, checksum_policy: policy) }
    end
    [:verify_if_available, 'verify-if-available', 'verify-if_available', 'verify_if-available'].each do |policy|
      options = {checksum_policy: policy, checksum_key: KEY}
      assert_equal(signed, Sereal.encode('test', protocol: 7, **options))
      assert_equal('test', Sereal.decode(signed, **options))
      assert_raise_message(/verification failed/) { Sereal.decode(signed, checksum_policy: policy, checksum_key: wrong) }
      warnings = capture_warnings { assert_equal('test', Sereal.decode(signed, checksum_policy: policy)) }
      assert_match(/no checksum_key/, warnings)
    end
    [:ignore, :ignore_warn, 'ignore-warn'].each do |policy|
      assert_equal(signed, Sereal.encode('test', protocol: 7, checksum_key: KEY, checksum_policy: policy))
      warnings = capture_warnings do
        assert_equal('test', Sereal.decode(signed, checksum_policy: policy, checksum_key: wrong))
      end
      if policy == :ignore
        assert_empty(warnings)
      else
        assert_match(/ignoring Sereal checksum/, warnings)
      end
    end
    [:verifyavailable, "require_v3\0", 'Require-v2', 1].each do |policy|
      assert_raise(ArgumentError) { Sereal.decode(plain, checksum_policy: policy) }
      assert_raise(ArgumentError) { Sereal.encode('test', checksum_policy: policy) }
    end
  end

  def test_unknown_checksum_type
    packet = Sereal.encode('test', protocol: 7, checksum_key: KEY)
    packet.setbyte(6, 3)
    warnings = capture_warnings do
      assert_equal('test', Sereal.decode(packet, checksum_key: KEY, checksum_policy: :verify_if_available))
    end
    assert_match(/unsupported checksum type/, warnings)
    assert_equal('test', Sereal.decode(packet, checksum_policy: :ignore))
    [:die, :require_v3].each do |policy|
      assert_raise_message(/unsupported checksum type/) { Sereal.decode(packet, checksum_key: KEY, checksum_policy: policy) }
    end
  end

  def test_ignore_checks_envelope_lengths
    signed = Sereal.encode('test', protocol: 7, checksum_key: KEY)
    assert_raise(RangeError) { Sereal.decode(signed.chop, checksum_policy: :ignore) }
    signed.setbyte(7, 8)
    assert_raise_message(/invalid checksum length/) { Sereal.decode(signed, checksum_policy: :ignore) }
  end

  def test_required_checksum_modes
    plain = Sereal.encode(42)
    signed = (0..2).map { |type| Sereal.encode(42, protocol: 7, checksum_key: KEY, checksum_type: type) }
    names = [[:require, :require_key, 'require-key', :require_v1, 'require-v1'],
             [:require_v2, 'require-v2'], [:require_v3, 'require-v3']]
    names.each_with_index do |aliases, minimum_type|
      aliases.each do |policy|
        options = {checksum_policy: policy, checksum_key: KEY}
        assert_raise(ArgumentError) { Sereal.encode(42, protocol: 7, checksum_policy: policy) }
        assert_raise(ArgumentError) { Sereal.decode(signed.last, checksum_policy: policy) }
        assert_raise_message(/checksum is required/) { Sereal.decode(plain, **options) }
        signed.each_with_index do |packet, type|
          if type < minimum_type
            assert_raise_message(/requires checksum mode/) { Sereal.decode(packet, **options) }
            assert_raise(ArgumentError) { Sereal.encode(42, protocol: 7, checksum_type: type, **options) }
          else
            assert_equal(42, Sereal.decode(packet, **options))
            assert_equal(packet, Sereal.encode(42, protocol: 7, checksum_type: type, **options))
          end
        end
      end
    end
  end

  def test_require_checksum_with_policy
    plain = Sereal.encode(42)
    weak = Sereal.encode(42, protocol: 7, checksum_type: 0, checksum_key: KEY)
    options = {require_checksum: true, checksum_key: KEY}
    [:die, :verify_if_available].each do |policy|
      assert_raise_message(/checksum is required/) { Sereal.decode(plain, checksum_policy: policy, **options) }
      assert_equal(42, Sereal.decode(weak, checksum_policy: policy, **options))
    end
    assert_raise_message(/requires checksum mode v3/) { Sereal.decode(weak, checksum_policy: :require_v3, **options) }
    [:ignore, 'ignore-warn'].each do |policy|
      assert_raise(ArgumentError) { Sereal.decode(weak, checksum_policy: policy, **options) }
    end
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

  def capture_warnings
    original = $stderr
    $stderr = StringIO.new
    yield
    $stderr.string
  ensure
    $stderr = original
  end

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
