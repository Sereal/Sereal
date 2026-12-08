# encoding: utf-8
require 'socket'
require 'thread'
require 'test/unit'
require ENV['USE_CURRENT_DIRECTORY'] ? File.absolute_path(File.join(File.dirname(__FILE__),'..','lib','sereal')) : 'sereal'

class ZXCNOSRL
end

class ZXCFile
  attr_accessor :path
  def initialize(path)
    @path = path
  end
  def FREEZE(serializer)
    @path
  end
  def self.THAW(serializer,path)
    self.new(path)
  end
end
class ZXCFREEZE
  class InnerClass
    attr_accessor :value
    def initialize(value)
      @value = value
    end
    def FREEZE(serializer)
      [value]
    end
    def self.THAW(serializer,*a)
      new(*a)
    end
  end

  attr_accessor :z,:x,:c,:serializer
  def initialize(z,x,c)
    @z = z
    @x = x
    @c = c
  end
  def FREEZE(serializer)
    [ @z, @x, @c ]
  end
  def self.THAW(serializer,*a)
    r = self.new(*a)
    r.serializer = serializer
    r
  end
end
class ZXC
  attr_accessor :z,:x,:c
  def initialize
    @z = 'z'
    @x = 'x'
    @c = 'c'
  end
  def to_srl
    { "z" => @z, "x" => @x, "c" => @c }
  end
end
class SerealPerlObject
  def value
    @value
  end
  def klass
    @class
  end
end
Time.class_eval do
  def FREEZE(serializer)
    to_a
  end
  def self.THAW(serializer,*a)
    mktime(*a)
  end
end

class TestSereal < Test::Unit::TestCase
  def recode(obj,safe = false)
    Sereal.decode(Sereal.encode(obj),safe)
  end

  def test_perl_object
    x = Sereal.decode(File.open(File.join(File.dirname(__FILE__),'example-perl-object.srl')).read,Sereal::THAW)
    assert_equal(x[0].class, SerealPerlObject)
    assert_equal(x[1].class, SerealPerlObject)
    assert_equal(x[1].klass, 'HTTP::Tiny')
    assert_equal(x[1].value["timeout"], 60)
    assert_equal(x[2].path,"/tmp/aaa.txt")
    assert_equal(x[3].path,"/tmp/aaa.txt")
  end

  def test_copy
    obj = "bazinga"
    a = [obj,"bazinga",obj]
    x = Sereal.decode(Sereal.encode(a,Sereal::COPY|Sereal::REF),Sereal::REF)
    assert_equal(x[0],x[1],x[2])
    assert_not_equal(x[0].object_id,x[1].object_id)
    assert_equal(x[0].object_id,x[2].object_id)
    assert Sereal.encode(a,Sereal::COPY|Sereal::REF).length < Sereal.encode(a,Sereal::REF).length
  end

  def test_copy_only_deduplicates_strings
    [2, 7].each do |version|
      values = [[1], [1], { 'key' => 1 }, { 'key' => 1 }]
      packet = Sereal.encode(values, Sereal::COPY, protocol: version)
      assert_equal(values, Sereal.decode(packet, paranoid: true))

      ['short'.b, 'long'.b * 10, 'λ'].each do |item|
        values = [item, item.dup, item]
        packet = Sereal.encode(values, Sereal::COPY | Sereal::REF, protocol: version)
        assert_operator(packet.bytesize, :<, Sereal.encode(values, Sereal::REF, protocol: version).bytesize)
        a, b, c = Sereal.decode(packet, paranoid: true)
        assert_equal(item, b)
        assert_equal(a.encoding, b.encoding)
        assert_not_same(a, b)
        assert_same(a, c)
      end
    end
  end

  def test_legacy_container_copy
    # Older Ruby writers used compact tags for small containers and bare
    # ARRAY or HASH for larger ones.
    keys = ('a'..'o').to_a
    [[], {}, keys, Hash[keys.zip(keys)]].each do |value|
      first = Sereal.encode(value).byteslice(6..-1)
      packet = "=srl\x02\x00\x42".b + first + [0x2f, 2].pack('C*')
      a, b = Sereal.decode(packet)
      assert_equal(value, b)
      assert_not_same(a, b)
      assert_equal([a, b], Sereal.decode(packet, paranoid: false))
      assert_raise_message(/invalid COPY target/) { Sereal.decode(packet, paranoid: true) }
    end
  end

  def copy_varint(n)
    o = ''.b
    while n >= 0x80
      o << ((n & 0x7f) | 0x80).chr
      n >>= 7
    end
    o << n.chr
  end

  # level k is [COPY of level k-1, COPY of level k-1]
  def nested_container_copy(levels)
    head = "\x28\x2b".b + copy_varint(levels + 1)
    pos = head.bytesize + 1
    body = "\x42\x01\x01".b
    prev = pos
    pos += 3
    levels.times do
      level = "\x42\x2f".b + copy_varint(prev) + "\x2f".b + copy_varint(prev)
      body << level
      prev = pos
      pos += level.bytesize
    end
    "=\xF3rl\x07\x00".b + head + body
  end

  def test_nested_legacy_container_copy_is_bounded
    # small nesting, as older writers produced, still decodes
    two = [[1, 1], [1, 1]]
    assert_equal([[two, two], [two, two]], Sereal.decode(nested_container_copy(3)).last)
    # each level doubles the output; the decoder stops instead of expanding
    started = Time.now
    assert_raise_message(/COPY expands to more than \d+ values/) do
      Sereal.decode(nested_container_copy(40))
    end
    assert_operator(Time.now - started, :<, 5)
  end

  def test_copy_limit_counts_only_the_current_document
    # A large first document must not raise the limit for the next one.
    big = Sereal.encode('x' * 1_000_000, protocol: 7)
    docs = []
    assert_raise_message(/COPY expands to more than 1048576 values/) do
      Sereal.decode(big + nested_container_copy(22)) { |doc| docs << doc }
    end
    assert_equal(1, docs.size)
  end

  def test_copy_and_ref_survive_gc_stress
    name = 'bazinga' * 10
    packet = Sereal.encode([name, name.dup, name], Sereal::COPY | Sereal::REF)
    GC.stress = true
    begin
      a, b, c = Sereal.decode(packet, Sereal::REF)
    ensure
      GC.stress = false
    end
    assert_equal([name] * 3, [a, b, c])
    assert_same(a, c)
    assert_not_same(a, b)
  end

  def test_string_copies_share_until_changed
    # [STR, COPY 4, COPY 4, ...]: the string tag sits at offset 4
    big = 'x' * 100_000
    body = "\x28\x2b".b + copy_varint(51) + "\x26".b + copy_varint(big.bytesize) + big
    50.times { body << "\x2f\x04".b }
    values = Sereal.decode("=\xF3rl\x07\x00".b + body)
    assert_equal([big] * 51, values)
    values[1] << '!'
    assert_equal(big, values[2])
    assert_equal(big + '!', values[1])
    assert_not_same(values[2], values[3])
  end

  def test_copy_of_integer
    packet = "=srl\x02\x00".b + [0x42, 1, 0x2f, 2].pack('C*')
    assert_raise_message(/invalid COPY target/) { Sereal.decode(packet) }
    assert_raise_message(/invalid COPY target/) { Sereal.decode(packet, paranoid: true) }
    assert_raise_message(/paranoid must be true or false/) { Sereal.decode(packet, paranoid: 1) }
  end

  def test_nested_class_thaw
    original = ZXCFREEZE::InnerClass.new("hello")
    recoded = Sereal.decode(Sereal.encode(original,Sereal::THAW),Sereal::THAW)
    assert_equal(ZXCFREEZE::InnerClass, recoded.class)
    assert_equal(original.value,recoded.value)
  end

  def test_thaw
    [ Sereal::THAW,Sereal::THAW|Sereal::COPY].each do |flags|
      x = [ZXCFREEZE.new(6,7,8),ZXCFREEZE.new(6,7,9),ZXCFREEZE.new(6,7,10)]
      y = ZXCFREEZE.new(6,7,10)
      frozen = x[0].FREEZE(Sereal::FREEZER)
      recoded = Sereal.decode(Sereal.encode(x,flags),flags)
      assert_raise(TypeError) do
        recoded = Sereal.decode(Sereal.encode(x,flags))
      end
      assert_equal(frozen,recoded[0].FREEZE(Sereal::FREEZER))
    end
  end

  def test_thaw_tdata
    original = Time.now # Time is a T_DATA not a T_OBJECT
    recoded = Sereal.decode(Sereal.encode(original,Sereal::THAW),Sereal::THAW)
    assert_equal(original.to_a, recoded.to_a)
  end

  def test_references
    string = "aaa"
    a = [ string,string,1,2,3 ]
    aa = [a,a]
    aaa = [aa, aa]
    [a,aa,aaa].each do |x|
      [Sereal::RAW,Sereal::SNAPPY,Sereal::SNAPPY_INCR].each do |c|
        recoded = Sereal.decode(Sereal.encode(x,Sereal::REF|c))
        assert_equal(x,recoded)
        assert_equal(recoded[0].object_id,recoded[1].object_id)
      end
    end
  end
  def test_compress
    obj = {"aaaaasdjkhaksjdhakjshdkjahsdkjhaskjhadkjshdkjashdkjhas"*20 => "b" * 100000}
    [Sereal::SNAPPY_INCR].each do |c|
      concat = ""
      10.times do 
          concat << Sereal.encode(obj,c)
      end
      Sereal.decode(concat) do |x|
        assert_equal x,obj
      end
    end
    assert_equal Sereal.decode(Sereal.encode(obj,Sereal::SNAPPY)), recode(obj)
    assert_equal Sereal.decode(Sereal.encode(obj,Sereal::SNAPPY_INCR)), recode(obj)
    assert Sereal.encode(obj,true).length < Sereal.encode(obj,false).length
  end
  def test_invalid
    assert_raise(TypeError) do 
      Sereal.decode("=srl")
    end
  end
  def test_numbers
    [0,1,2,3,4,15,16,17,2**30,2**31,2**32,2**61,(2**64)-1,0.1,Float(2**64),2.1**956].each do |i|
      [i,-i].each do |x|
        if (i > (2**63))
          x = i
        end
        begin
          assert_equal x,recode(x),"testing: #{x.to_s}"
        rescue Exception => e
          raise "failed to recode #{x} - #{e.message}"
        end
      end
    end
  end
  def test_numbers_end
    [(2**64),-(2**64)].each do |x|
      assert_raise(RangeError) do
        recode(x);
      end
    end
  end
  def test_nil
    assert_equal recode(nil),nil
  end

  def test_true
    assert_equal recode(true),true
  end

  def test_false
    assert_equal recode(false),false
  end

  def test_array
    a = ["a"]
    assert_equal recode(a),a
  end
  def test_zxc
    x = ZXC.new
    assert_equal recode(x),x.to_srl
    assert_raise(NoMethodError) do
        recode(ZXCNOSRL.new)
    end
  end
  def test_sym
    #symbols are converted
    assert_equal "x", recode(:x)
  end
  def test_hash
    a = {"a" => "b"}
    assert_equal recode(a),a
  end
  def test_regexp
    [/aaa./i,/aaa/m,/aaa/x,/aaa/imx,/aaa/].each do |x|
      assert_equal recode(x),x
    end
  end

  # Perl writes these modifiers; each must keep its Perl meaning in Ruby.
  PERL_REGEXPS = {
    'a'    => ['3df3726c03002c665265676578702831625c776161'].pack('H*'),
    'm'    => ['3df3726c03002c665265676578702831635e6124616d'].pack('H*'),
    'msix' => ['3df3726c03002c6652656765787028316161646d736978'].pack('H*'),
    'n'    => ['3df3726c03002c66526567657870283163286129616e'].pack('H*'),
    'n2'   => ['3df3726c03002c665265676578702831685e28612928622924616e'].pack('H*'),
    's'    => ['3df3726c03002c66526567657870283163612e626173'].pack('H*'),
    'u'    => ['3df3726c03002c6652656765787028312703e298ba6175'].pack('H*'),
    'xx'   => ['3df3726c03002c665265676578702831655b6120625d627878'].pack('H*'),
  }

  def test_perl_regexp_modifiers_keep_their_meaning
    # Perl blesses every regexp into Regexp, which decodes to a plain Regexp.
    perl = PERL_REGEXPS.transform_values { |packet| Sereal.decode(packet) rescue $! }
    # Perl m: ^ and $ at line breaks, as Ruby always does.
    assert_equal(/^a$/, perl['m'])
    assert_match(perl['m'], "x\na\ny")
    # Perl s: dot matches newline, Ruby's MULTILINE.
    assert_equal(/a.b/m, perl['s'])
    assert_match(perl['s'], "a\nb")
    assert_equal(/a/mix, perl['msix'])
    # Perl u is Unicode rules for \w and friends; Ruby defaults to ASCII.
    assert_equal(Regexp.new("(?u)☺"), perl['u'])
    # Perl a: ASCII rules, so \w does not match an accented letter.
    assert_equal(Regexp.new('(?a)\w'), perl['a'])
    assert_no_match(perl['a'], "é")
    # Perl n: unnamed groups do not capture.
    assert_equal(/(?:a)/, perl['n'])
    assert_equal(/^(?:a)(?:b)$/, perl['n2'])
    assert_equal(1, perl['n2'].match("ab").size)
    # The parentheses of a group condition are not a group.
    cond = Sereal.decode(['3df3726c03002c665265676578702831755e283f3c783e61293f283f283c783e29627c632924616e'].pack('H*'))
    assert_match(cond, "ab")
    assert_match(cond, "c")
    assert_no_match(cond, "b")
    # xx has no exact Ruby equivalent; it matches the same strings apart
    # from blanks inside bracket classes.
    assert_equal(/[a b]/x, perl['xx'])
    # A modifier Perl never writes is refused.
    assert_raise_message(/unknown Perl regexp modifier z/) do
      Sereal.decode(['3df3726c0300316161617a'].pack('H*'))
    end
  end

  def test_other_perl_classes_keep_their_wrapper
    # OBJECT "Regexx" REFN REGEXP "a" "": only the class Regexp is dropped.
    packet = ['3df3726c03002c665265676578782831616160'].pack('H*')
    value = Sereal.decode(packet)
    assert_kind_of(SerealPerlObject, value)
    assert_equal(/a/, value.value)
  end

  def test_regexp_modifiers_written_for_perl
    # Ruby's anchors always match at line breaks (Perl m); MULTILINE is s.
    packet = Sereal.encode(/a.b/mix)
    assert(packet.end_with?("msix"), packet.inspect)
    assert(Sereal.encode(/a/).end_with?("\x61\x61m".b), Sereal.encode(/a/).inspect)
  end
  def test_utf
    a = "§§§§".encode("UTF-8")
    assert_equal recode(a),a
    assert_equal recode(a).encoding, a.encoding
    ascii = "a".encode("ASCII-8BIT")
    assert_equal recode(ascii).encoding,ascii.encoding
  end
  def test_recursion
    x = []
    x[0] = x
    assert_raise(ArgumentError) do 
      recode(x)
    end

    assert_nothing_raised do
      begin
        recode(x)
      rescue ArgumentError
      end
    end
  end
  def test_alias
    return 
    b = ["x"]
    a = [b,b,b,b]
    arr = Array.new(3,a)
    assert_equal arr.first.object_id,arr.last.object_id
    assert_equal arr.first.first.object_id,arr.last.last.object_id
    arr = recode(arr)
    assert_equal arr.first.object_id,arr.last.object_id
    assert_equal arr.first.first.object_id,arr.last.last.object_id
  end
  def test_stream
    bzbz = "bzbz"
    decoded = {"bbb"=>[0.123213, 1, 2, 3, "bzbz"], "aaa"=>[0.123213, 1, 2, 3, "bzbz"], "巴黎"=>{"123123"=>"巴黎"}}  
    Sereal.decode(File.open(File.join(File.dirname(__FILE__),"example.srl")).read) do |x|
      assert_equal(x,decoded)
    end
    decoded = {"bbb"=>[0.123213, 1, 2, 3, bzbz * 100], "aaa"=>[0.123213, 1, 2, 3, bzbz * 100], "巴黎"=>{"123123"=>"巴黎"}}  

    ['example-stream-snappy-i.srl','example-stream-no-snappy-i.srl'].each do |f|
      i = 1
      prev = nil
      Sereal.decode(File.open(File.join(File.dirname(__FILE__),f)).read) do |x|
        if (prev)
          assert_not_equal(prev,x["bbb"].object_id)
        end
        assert_equal(x["bbb"].object_id,x["aaa"].object_id)
        decoded["i"] = i
        assert_equal(decoded,x)
        i += 1
        prev = x["bbb"].object_id
      end
      i = 1
      assert_raise(TypeError) do
        x = Sereal.decode(File.open(File.join(File.dirname(__FILE__),f)))
      end
      prev = nil
      Sereal.decode(File.open(File.join(File.dirname(__FILE__),f))) do |x|
        if (prev)
          assert_not_equal(prev,x["bbb"].object_id)
        end
        assert_equal(x["bbb"].object_id,x["aaa"].object_id)
        decoded["i"] = i
        assert_equal(decoded,x)
        i += 1
        prev = x["bbb"].object_id
      end
    end
  end
end
