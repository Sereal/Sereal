# encoding: utf-8
require 'test/unit'
require ENV['USE_CURRENT_DIRECTORY'] ? File.absolute_path(File.join(File.dirname(__FILE__),'..','lib','sereal')) : 'sereal'

# Documents written by Perl's Sereal::Encoder 7.009 (test/perl/make_fixtures.pl).
# The float128 files come from a quadmath perl; the rest from a double perl.
class TestSerealPerlFixtures < Test::Unit::TestCase
  DIR = File.join(File.dirname(__FILE__), 'fixtures', 'perl')

  def doc(name)
    File.binread(File.join(DIR, "#{name}.srl"))
  end

  def decode(name, flags = nil)
    Sereal.decode(doc(name), flags)
  end

  def test_basic_in_every_supported_version
    (1..7).each do |v|
      assert_equal(v, doc("basic-v#{v}").getbyte(4) & 0x0f)
      assert_equal([1, -17, 'abc', 1.5, [2]], decode("basic-v#{v}"), "protocol #{v}")
    end
  end

  def test_v1_snappy_reference_offset
    incremental = doc('v1-snappy')
    assert_equal(2, incremental.getbyte(4) >> 4)
    payload_at = 7 + incremental.bytes.drop(6).index { |byte| byte < 128 }
    legacy = "=srl\x11\x00".b + incremental.byteslice(payload_at..-1)
    [incremental, legacy].each do |packet|
      value = Sereal.decode(packet)
      assert_equal([[1, 2], [1, 2], 'abc' * 30], value)
      assert_same(value[0], value[1])
    end
  end

  def test_portable_floats
    # Perl writes the smallest exact format: binary32 for 0.5 and -2.25
    assert_equal(0x22, doc('v7-floats').getbyte(9), 'FLOAT tag')
    f = decode('v7-floats')
    assert_equal([0.5, -2.25, 0.1, 1e300, 5e-324, Float::INFINITY, -Float::INFINITY, 0.0], f)
  end

  def test_float_128
    f = decode('v7-float128')
    assert_equal(0.1, f[0])            # binary128 0.1 rounds to the double 0.1
    assert_equal(1.0 / 3, f[1])
    assert_equal(0.0, f[2])            # half the smallest subnormal ties to even (zero)
    assert_equal(0.0, f[3])            # far below binary64 range
    # v6 FLOAT_128 is native order, which is little endian here
    assert_equal([0.1, 1.0 / 3], decode('v6-float128')) if [1].pack('S') == [1].pack('v')
  end

  def test_integers
    assert_equal([-1, -16, -17, -300, -2**63, 2**64 - 1, 15, 16], decode('v7-integers'))
  end

  def test_booleans_and_undef
    assert_equal([true, false], decode('v7-booleans'))
    assert_equal([nil, nil], decode('v7-undefs'))
  end

  def test_vstrings
    v = decode('v7-vstrings')
    assert_equal(["\x01\x02\x03".b, 'ABC'.b, "Ĭ\u0001"], v)
    assert_equal(Encoding::UTF_8, v[2].encoding)
  end

  def test_strings
    s = decode('v7-strings')
    # a Perl string without the UTF-8 flag is sent as BINARY: Latin-1 bytes here
    assert_equal(['plain', "\xE9t\xE9".b, 'été', '☺', 'x' * 40], s)
    assert_equal([Encoding::ASCII_8BIT, Encoding::UTF_8], s[1, 2].map(&:encoding))
  end

  def test_shared_references
    s = decode('v7-shared')
    assert_equal([[1, 2], [1, 2], 'shared text', 'shared text'], s)
    assert_same(s[0], s[1])
  end

  def test_object_and_weak_reference
    o = decode('v7-object')
    assert_equal(SerealPerlObject, o.class)
    assert_equal('Some::Class', o.instance_variable_get(:@class))
    assert_equal({ 'a' => 1 }, o.instance_variable_get(:@value))
    parent, child = decode('v7-weak')
    assert_same(parent, child['parent'])
  end

  def test_compression
    big = decode('v7-big')
    assert_equal(20, big.size)
    assert_equal([7] * 20, big['key7'])
    { 'v7-snappy' => 2, 'v7-zlib' => 3, 'v7-zstd' => 4 }.each do |name, type|
      assert_equal(type, doc(name).getbyte(4) >> 4, name)
      begin
        assert_equal(big, decode(name), name)
      rescue TypeError => e
        raise unless e.message =~ /built without/
        omit("#{name}: #{e.message}")
      end
    end
  end
end
