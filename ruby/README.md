# Sereal < Object

(from gem sereal-0.0.10)
---
Encode/Decode object using Sereal binary protocol:
https://github.com/Sereal/Sereal/blob/master/sereal_spec.pod

## install:

    $ gem install sereal

or you can build it from github which requires: 
1.  rake compiler - `gem install rake-compiler`
    (https://github.com/luislavena/rake-compiler)
2.  ruby 1.9+ or rubinius supporting 1.9+


    $ git clone https://github.com/Sereal/Sereal
    $ cd Sereal/ruby  
    $ gem build sereal.gemspec
    $ gem install sereal-0.0.?.gem

## Wire versions

`Sereal.encode` defaults to wire version 2. To write portable v7 packets,
select `protocol: 7`. Compression defaults to `:raw`. Use `compression:
:snappy` for incremental Snappy or select `:zlib` or `:zstd` when built
with the corresponding libraries. The existing `Sereal::SNAPPY_INCR`
flag also selects incremental Snappy.

```ruby
require 'sereal'

packet = Sereal.encode({ 'answer' => 42 }, protocol: 7, compression: :snappy)
value = Sereal.decode(packet)
```

The decoder reads versions 1 through 7. It supports raw data and Snappy,
plus zlib and Zstd when the extension detects their development libraries
at build time. Zstd requires libzstd 1.4.0 or later. Each compressed body
has a 256 MiB uncompressed size limit by default. Pass
`max_uncompressed_size: bytes` to `Sereal.decode` to set the limit.
Zero rejects nonempty compressed bodies. Pass `max_uncompressed_size: nil`
to allow the full 32-bit body size range. Raw packets are outside this limit.

The decoder rounds `FLOAT_128` to a Ruby `Float`, treats `WEAKEN` as an
ordinary reference, and rejects v7 native `LONG_DOUBLE`. Cycles through
Perl scalar references or blessed scalar values can fail to decode.

Perl blesses every regexp into `Regexp`, so the decoder returns a Perl
regexp as a plain Ruby `Regexp`, not a `SerealPerlObject`. Regexp
modifiers keep their Perl meaning as closely as Ruby allows. Perl `s`
becomes Ruby `m`, and Ruby `m` is written as Perl `s`. Ruby's `^` and
`$` always match at line breaks, as Perl's do under `m`, so Ruby writes
`m` on every regexp and needs nothing for it when reading. A Perl regexp
without `m` still matches at line breaks in Ruby. Perl `u` and `a`
choose Unicode or ASCII rules for `\w`, `\d`, `\s` and POSIX classes;
Ruby defaults to ASCII, so they become an inline `(?u)` or `(?a)` at the
start of the pattern, which Perl reads back unchanged. Perl `n` turns
unnamed groups into `(?:...)`, so they do not capture. Ruby refuses
numbered backreferences in a pattern that has named groups, so a Perl
pattern mixing the two fails to decode. Perl `l`, `d` and `p` do not
change what a pattern matches and are ignored. Perl `xx` becomes `x`, so
blanks inside a bracket class stay literal. Any other modifier raises a
`TypeError`. Ruby's regexp engine may also reject Perl-only syntax.

Use the v7 writer for Perl interoperability. It writes little-endian floats
and accepts string or symbol hash keys. Ruby binary strings (`ASCII-8BIT`,
including `String#b`) encode as bytes. Other strings and symbols encode as
UTF-8 text, including ASCII text. With `Sereal::REF`, shared arrays,
hashes and cycles retain their identities. The legacy v2 writer keeps its
older framing, including bare large arrays and hashes and the non-incremental
`Sereal::SNAPPY` mode. Perl may reject those v2 packets.

## Keyed checksums

Ruby verifies all three checksum types in v6 and v7 packets. Pass the
same 16-byte binary key on both sides. If the application shares a
secret of a different length, `Sereal.prepare_checksum_key(secret, salt)`
derives the same key as Perl. The salt is optional.

```ruby
key = Sereal.prepare_checksum_key(ENV.fetch('SEREAL_SECRET'))
packet = Sereal.encode('hello', protocol: 7, checksum_key: key)
value = Sereal.decode(packet, checksum_key: key, checksum_policy: :require_v3)
```

The v7 writer defaults to checksum type 2 (SipHash-3-6-128). Set
`checksum_type: 0` for SipHash-2-4-64 or `checksum_type: 1` for
SipHash-2-4-128. All supported compression modes work with a checksum.
For a protected non-incremental Snappy packet (wire type 9), pass the
`Sereal::SNAPPY` flag.

Pass `checksum_policy` as a string or symbol. You can use a hyphen or
an underscore at each separator, so `"verify-if_available"` and
`:verify_if_available` select the same policy.

| Decoder policy | Behavior |
| --- | --- |
| `die` or `allow_unsigned` (Ruby default) | Accept unsigned packets and verify every signed packet. |
| `verify_if_available` | Accept unsigned packets. Verify signed packets when the key is available and the checksum type is supported. Otherwise warn and decode the signed packet without verification. |
| `require`, `require_key`, or `require_v1` | Require a key and verify every packet, including packets read in a block. |
| `require_v2` or `require_v3` | Require verification and reject a checksum mode below the named version. Modes v1, v2 and v3 correspond to checksum types 0, 1 and 2. |
| `ignore` or `ignore_warn` | Skip verification. With `ignore_warn`, warn for each signed packet. |

Ruby verifies packets before decompressing the body or invoking `THAW`.
A checksum mismatch raises an error whenever verification is performed.
The decoder option `require_checksum: true` sets a minimum of
`require_v1`. You can combine it with a stronger policy. Combining it
with `ignore` or `ignore_warn` raises an error.

The encoder accepts the same names. The `require` policies require a
key and enforce their minimum checksum mode. With the other policies,
the encoder signs when you supply a key.

## serialize:
    require 'sereal'
    Sereal.encode(object)

### serializing objects
if Sereal::THAW option is given the encoder will try to call FREEZE() instance
method on the object beeing serialized, and it will serialize the class name +
the output of FREEZE (look the THAW constant for more information) if the
object does not respond to FREEZE it will call `to_srl` and serialize the
result of that
## deserialize:
    require 'sereal'
    Sereal.decode(blob) 

If the blob contains multiple compressed objects sub-blobs you should call it
with:

    Sereal.decode(blob) do |decoded|
       # do something with the decoded object
    end

otherwise only the first decoded object will be returned
### stream decoding
there is also streaming support which takes any kind of IO object like socket,
or just regular File, and it is really easy to use:

    Sereal.decode(STDIN) do |decoded|
      # do something with the decoded object
    end

it works both with SNAPPY_INCR and with just combined sereal packets. another
example but with TCPSocket:

    s = TCPSocket.new 'localhost', 2000
    Sereal.decode(s) do |decoded|
      # do something with the decoded object
    end

### multiple packets in one buffer
it also supports decoding of multiple packets in one buffer:

    buf = ""
    buf << Sereal.encode([1,2,3],Sereal::SNAPPY_INCR)
    buf << Sereal.encode([3,4,5])
    buf << Sereal.encode([7,8,9],Sereal::SNAPPY_INCR)
    Sereal.decode(buf) do |decoded|
      p decoded
    end

## Sereal.encode() and Sereal.decode() accept:
1.  compression types: RAW, SNAPPY_INCR, and SNAPPY
2.  flags: REF, COPY, THAW and DEBUG


flags and compression types can be used in combinations like:

    Sereal.encode([1,2,3],Sereal::REF|Sereal::COPY|Sereal::THAW|Sereal::SNAPPY_INCR)

but you can not use 2 types of compression in the same time

## LZ4
For brief period (version 0.0.5 to 0.0.6) there was a support for LZ4 and
LZ4HC, which was pushed to the master branch by mistake. if you are depending
on it please convert yout data using `bin/rsrl` or just use `0.0.5` version of
the sereal gem.

    gem 'sereal', '= 0.0.5'
    #or
    $ gem install sereal -v 0.0.5
---
# Constants:

### COPY

`Sereal::COPY` lets the encoder reuse a previous string with the same
value. Each COPY decodes to a separate Ruby string; copies of one string
share its buffer until one of them is changed. Combine COPY with
`Sereal::REF` to preserve the identity of shared objects as well.

```ruby
name = "bazinga"
packet = Sereal.encode([name, name.dup, name], Sereal::COPY | Sereal::REF)
a, b, c = Sereal.decode(packet, paranoid: true)
a == b        # true
a.equal?(b)   # false
a.equal?(c)   # true
```

With `paranoid: true`, the decoder accepts COPY only when it points
directly to SHORT_BINARY, BINARY or STR_UTF8. This rule applies to every
wire version. By default the decoder also accepts COPY of arrays and
hashes for compatibility with older Ruby writers. Such a COPY can name a
container that itself holds COPYs. The decoder counts the values produced
across these COPYs and starts again for each document. The limit starts at
1,048,576 values and can grow to 16 times the bytes read in the current
document before each outermost container COPY.

DEBUG
:   enable debug output

        name = "john"
        Sereal.decode([name,name],Sereal::REF|Sereal::DEBUG)

    procudes:

        initialized (s) with compression type: 0 { p: 6, s: 14, l: 0, h: 0 }  method_sereal_decode()
        header end at 6 { p: 6, s: 14, l: 0, h: 6 }  method_sereal_decode()
          tracking object of class: String(id: 7678920) at position: 8 { p: 12, s: 14, l: 2, h: 6 }  sereal_to_rb_object()
          object: String: john { p: 12, s: 14, l: 2, h: 6 }  sereal_to_rb_object()
          reading reference from offset: 8, id: 7678920 { p: 14, s: 14, l: 2, h: 6 }  s_read_ref()
          object: String: john { p: 14, s: 14, l: 2, h: 6 }  sereal_to_rb_object()
         object: Array: ["john", "john"] { p: 14, s: 14, l: 1, h: 6 }  sereal_to_rb_object()
FREEZER
:   the argument given to FREEZE() and THAW() as serializer which at the
    moment is:

        :Sereal
RAW
:   intructs the encoder to use no compression (default)

        Sereal.encode(object,Sereal::RAW)
REF
:   (can also be used with any compression type/RAW) instructs the encoder to
    keep track of object_ids and when it sees that object with the same id has
    already been encoded, it just creates REFP reference with offset to the
    first item so:
        name = "john doe"
        object = [ name, name ]
        Sereal.encode(name,Sereal::REF|Sereal::SNAPPY_INCR)

    will actually create something that looks like:

        000006/000001: 42  066 ARRAYREF(2)
        000007/000002: 68* 232   SHORT_BINARY(8): 'john doe'
        000016/000011: 29  041   REFP(2)

    instead of:

        000006/000001: 42  066 ARRAYREF(2)
        000007/000002: 68  104   SHORT_BINARY(8): 'john doe'
        000016/000011: 68  104   SHORT_BINARY(8): 'john doe'

    as you can see Sereal saved us 7 bytes

    this can hurts performance because the encoder must get the object_id of
    every encoded object, and put it in a hash with the current position, so
    it can be looked up later
SNAPPY
:   instructs the encoder to use Snappy compression nb: this is Sereal
    protocol version 1 only do not use it if possible.

        Sereal.encode(object,Sereal::SNAPPY)
SNAPPY_INCR
:   instructs the encoder to use Snappy compression but with support for
    incremental packet (meaning you can combine packets into one big blob of
    data and the encoder will be confident that there is no corruption,
    because the SNAPPY_INCR packet contains the uncompressed length)

        Sereal.encode(object,Sereal::SNAPPY_INCR)
THAW
:   add support for FREEZE/THAW it calls `object.FREEZE(:Sereal)` and it
    serializes the result of that with the object's class name, when
    deserializing it calls  `class.THAW(:Sereal,the output of FREEZE)`

        class StorableFile
          attr_accessor :path
          def initialize(path,pos)
            @path = path
            @pos = pos
          end
          def read
            @pos += 1
          end
          def FREEZE(serializer)
            [@path,@pos]
          end
          def self.THAW(serializer,path,pos)
            self.new(path,pos)
          end
        end

        obj = StorableFile.new("/tmp/sereal.txt",0)
        obj.read # read some data
        encoded = Sereal.encode(obj,Sereal::THAW)
        # this actually encodes something like:
        #   'StorableFile' -> [ "/tmp/sereal.txt", 1 ]
        restored = Sereal.decode(encoded,Sereal::THAW)
        # this will call Sereal.THAW(:Sereal,"/tmp/sereal.txt",1)

    as you can see the array returned from FREEZE is exploded into arguments
    for THAW, FREEZE **MUST** return array, otherwise the encoder throws
    TypeException. **BOTH** encoder **AND** decoder must be started with
    Sereal::THAW option in order for it to work properly


