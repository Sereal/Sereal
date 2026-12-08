package Sereal::Encoder;
use 5.014;
use strict;
use warnings;
use Carp qw/croak/;
use XSLoader;

our $VERSION    = '7.011';
our $XS_VERSION = $VERSION; $VERSION = eval $VERSION;

our $ChecksumPolicy;
our $UnknownOptionPolicy;
our $ChecksumMode;
our $DefaultKey;
$Sereal::ChecksumMode = $ENV{SEREAL_CHECKSUM_MODE}
    if !defined($Sereal::ChecksumMode)
    && defined( $ENV{SEREAL_CHECKSUM_MODE} )
    && length( $ENV{SEREAL_CHECKSUM_MODE} );
$ChecksumMode = $ENV{SEREAL_ENCODER_CHECKSUM_MODE}
    if !defined($ChecksumMode)
    && defined( $ENV{SEREAL_ENCODER_CHECKSUM_MODE} )
    && length( $ENV{SEREAL_ENCODER_CHECKSUM_MODE} );
$Sereal::ChecksumPolicy = $ENV{SEREAL_CHECKSUM_POLICY}
    if !defined($Sereal::ChecksumPolicy)
    && defined( $ENV{SEREAL_CHECKSUM_POLICY} )
    && length( $ENV{SEREAL_CHECKSUM_POLICY} );
$ChecksumPolicy = $ENV{SEREAL_ENCODER_CHECKSUM_POLICY}
    if !defined($ChecksumPolicy)
    && defined( $ENV{SEREAL_ENCODER_CHECKSUM_POLICY} )
    && length( $ENV{SEREAL_ENCODER_CHECKSUM_POLICY} );
$Sereal::UnknownOptionPolicy = $ENV{SEREAL_UNKNOWN_OPTION_POLICY}
    if !defined($Sereal::UnknownOptionPolicy)
    && defined( $ENV{SEREAL_UNKNOWN_OPTION_POLICY} )
    && length( $ENV{SEREAL_UNKNOWN_OPTION_POLICY} );
$UnknownOptionPolicy = $ENV{SEREAL_ENCODER_UNKNOWN_OPTION_POLICY}
    if !defined($UnknownOptionPolicy)
    && defined( $ENV{SEREAL_ENCODER_UNKNOWN_OPTION_POLICY} )
    && length( $ENV{SEREAL_ENCODER_UNKNOWN_OPTION_POLICY} );

# Make sure to keep these constants in sync with the C code in srl_encoder.c.
# I know they could be exported from C using things like ExtUtils::Constant,
# but that's too much of a hassle for just three numbers.
#start-no-tidy
my ($compress_consts, $full_consts);
BEGIN {
$compress_consts= {
    SRL_UNCOMPRESSED => 0,
    SRL_SNAPPY       => 1,
    SRL_ZLIB         => 2,
    SRL_ZSTD         => 3,
};
$full_consts=
#begin generated
{
  'SRL_F_ALIASED_DEDUPE_STRINGS' => 4096,
  'SRL_F_CANONICAL_REFS' => 32768,
  'SRL_F_COMPRESS_SNAPPY' => 64,
  'SRL_F_COMPRESS_SNAPPY_INCREMENTAL' => 128,
  'SRL_F_COMPRESS_ZLIB' => 256,
  'SRL_F_COMPRESS_ZSTD' => 262144,
  'SRL_F_CROAK_ON_BLESS' => 4,
  'SRL_F_DEDUPE_STRINGS' => 2048,
  'SRL_F_ENABLE_FREEZE_SUPPORT' => 16384,
  'SRL_F_ENCODER_COMPRESS_FLAGS_MASK' => 262592,
  'SRL_F_FREEZE_DENY_SERIALIZE' => 1048576,
  'SRL_F_NOWARN_UNKNOWN_OVERLOAD' => 512,
  'SRL_F_NO_BLESS_OBJECTS' => 8192,
  'SRL_F_REFUSE_OBJECTS' => 4194304,
  'SRL_F_REUSE_ENCODER' => 2,
  'SRL_F_SHARED_HASHKEYS' => 1,
  'SRL_F_SORT_KEYS' => 1024,
  'SRL_F_SORT_KEYS_PERL' => 65536,
  'SRL_F_SORT_KEYS_PERL_REV' => 131072,
  'SRL_F_STRINGIFY_UNKNOWN' => 16,
  'SRL_F_UNDEF_UNKNOWN' => 8,
  'SRL_F_USE_NATIVE_LONG_DOUBLE' => 2097152,
  'SRL_F_USE_STANDARD_DOUBLE' => 524288,
  'SRL_F_WARN_UNKNOWN' => 32,
  '_FLAG_NAME' => [
                    'COMPRESS_SNAPPY',
                    'COMPRESS_SNAPPY_INCREMENTAL',
                    'COMPRESS_ZLIB',
                    'COMPRESS_ZSTD',
                    'SHARED_HASHKEYS',
                    'REUSE',
                    'CROAK_ON_BLESS',
                    'UNDEF_UNKNOWN',
                    'STRINGIFY_UNKNOWN',
                    'WARN_UNKNOWN',
                    'COMPRESS_SNAPPY',
                    'COMPRESS_SNAPPY_INCREMENTAL',
                    'COMPRESS_ZLIB',
                    'NOWARN_UNKNOWN_OVERLOAD',
                    'SORT_KEYS',
                    'DEDUPE_STRINGS',
                    'ALIASED_DEDUPE_STRINGS',
                    'NO_BLESS_OBJECTS',
                    'ENABLE_FREEZE_SUPPORT',
                    'CANONICAL_REFS',
                    'SORT_KEYS_PERL',
                    'SORT_KEYS_PERL_REV',
                    'COMPRESS_ZSTD',
                    'USE_STANDARD_DOUBLE',
                    'FREEZE_DENY_SERIALIZE',
                    'USE_NATIVE_LONG_DOUBLE',
                    'REFUSE_OBJECTS'
                  ]
}; #end generated
}
use constant $compress_consts;
use constant $full_consts;
#end-no-tidy

use Exporter 'import';
our @EXPORT_OK = ( qw(
        encode_sereal
        encode_sereal_with_header_data
        prepare_checksum_key
        siphash24
        siphash24_128
        siphash36_128
        sereal_encode_with_object
    ),
    sort { $a cmp $b } (
        keys(%$compress_consts),
        keys(%$full_consts) ) );
our %EXPORT_TAGS = (
    all            => \@EXPORT_OK,
    compress_const => [ sort keys %$compress_consts ],
    full_const     => [ sort( keys(%$compress_consts), keys(%$full_consts) ) ],
);

# export by default if run from command line
our @EXPORT = ( ( caller() )[1] eq '-e' ? @EXPORT_OK : () );

sub CLONE_SKIP { 1 }

XSLoader::load( 'Sereal::Encoder', $XS_VERSION );
if ( !defined($DefaultKey) && defined( $ENV{SEREAL_ENCODER_DEFAULT_KEY} ) ) {
    my $key = $ENV{SEREAL_ENCODER_DEFAULT_KEY};
    if ( $key =~ /\A[0-9a-fA-F]{32}\z/ ) {
        $DefaultKey = pack( 'H*', $key );
    }
    else {
        warn
            "SEREAL_ENCODER_DEFAULT_KEY is not exactly 32 hexadecimal characters; normalizing with Sereal::Encoder::prepare_checksum_key()\n";
        $DefaultKey = prepare_checksum_key($key);
    }
}
unless ($Sereal::_DefaultKeyInitialized) {
    if ( !defined($Sereal::DefaultKey) && defined( $ENV{SEREAL_DEFAULT_KEY} ) ) {
        my $key = $ENV{SEREAL_DEFAULT_KEY};
        if ( $key =~ /\A[0-9a-fA-F]{32}\z/ ) {
            $Sereal::DefaultKey = pack( 'H*', $key );
        }
        else {
            warn
                "SEREAL_DEFAULT_KEY is not exactly 32 hexadecimal characters; normalizing with Sereal::Encoder::prepare_checksum_key()\n";
            $Sereal::DefaultKey = prepare_checksum_key($key);
        }
    }
    $Sereal::_DefaultKeyInitialized = 1;
}

sub encode_to_file {
    my ( $self, $file, $struct, $append ) = @_;
    $self = $self->new() unless ref $self;
    my $mode = $append ? ">>" : ">";
    open my $fh, $mode, $file
        or die "Failed to open '$file' for " . ( $append ? "append" : "write" ) . ": $!";
    print $fh $self->encode($struct)
        or die "Failed to print to '$file': $!";
    close $fh
        or die "Failed to close '$file': $!";
}

my $flags = sub {
    my ( $int, $ary ) = @_;
    return map { ( $ary->[$_] and $int & ( 1 << $_ ) ) ? $ary->[$_] : () } ( 0 .. $#$ary );
};

sub flag_names {
    my ( $self, $val ) = @_;
    return $flags->( defined $val ? $val : $self->flags, _FLAG_NAME );
}

1;

__END__

=encoding utf8

=head1 NAME

Sereal::Encoder - Fast, compact, powerful binary serialization

=head1 SYNOPSIS

  use Sereal::Encoder qw(encode_sereal sereal_encode_with_object);

  my $encoder = Sereal::Encoder->new({...options...});
  my $out = $encoder->encode($structure);

  # alternatively the functional interface:
  $out = sereal_encode_with_object($encoder, $structure);

  # much slower functional interface with no persistent objects:
  $out = encode_sereal($structure, {... options ...});

=head1 DESCRIPTION

This library implements an efficient, compact-output, and feature-rich
serializer using a binary protocol called I<Sereal>.
Its sister module L<Sereal::Decoder> implements a decoder for this format.
The two are released separately to allow for independent and safer upgrading.
This distribution requires Perl 5.14 or newer.
If you care greatly about performance, consider reading the L<Sereal::Performance>
documentation after finishing this document.

The Sereal protocol version emitted by this encoder implementation is currently
protocol version 7 by default. See L</FLOATING-POINT INTEROPERABILITY> for
floating-point compatibility with protocol versions 1 through 6 and other
Perl builds.
Protocol version 7 documents require a decoder with protocol version 7 support,
so upgrade the decoder before switching the encoder to its default output.

The protocol specification and many other bits of documentation
can be found in the github repository. Right now, the specification is at
L<https://github.com/Sereal/Sereal/blob/master/sereal_spec.pod>,
there is a discussion of the design objectives in
L<https://github.com/Sereal/Sereal/blob/master/README.pod>, and the output
of our benchmarks can be seen at
L<https://github.com/Sereal/Sereal/wiki/Sereal-Comparison-Graphs>.
For more information on getting the best performance out of Sereal, have a look
at the L</"PERFORMANCE"> section below.

=head1 CLASS METHODS

=head2 new

Constructs an encoder object. Optionally takes a hash reference of
options. Defaults are given below.

=head3 General Options

=head4 compress

If this option provided and true, compression of the document body is
enabled. As of Sereal version 4, three different compression techniques
are supported and can be enabled by setting C<compress> to the
respective named constants (exportable from the C<Sereal::Encoder>
module): Snappy (named constant: C<SRL_SNAPPY>), Zlib (C<SRL_ZLIB>) and
Zstd (C<SRL_ZSTD>). For your convenience, there is also a
C<SRL_UNCOMPRESSED> constant. Zlib requires protocol version 3 or later,
and Zstd requires protocol version 4 or later. The encoder throws an
error if either is requested for an older protocol version.

If this option is set, then the Snappy-related options below are
ignored. They are otherwise recognized for compatibility only.

=head4 compress_threshold

The size threshold (in bytes) of the uncompressed output below which
compression is not even attempted even if enabled. Defaults to one
kilobyte (1024 bytes). Set this to 0 and C<compress> to a
non-C<SRL_UNCOMPRESSED> value to always attempt to compress. Note that
the document will not be compressed if the resulting size will be bigger
than the original size (even if C<compress_threshold> is 0).

=head4 compress_level

If Zlib or Zstd compressions are used, then this option will set a
compression level: Zlib uses range from 1 (fastest) to 9 (best).
Defaults to 6. Zstd uses range from 1 (fastest) to 22 (best). Default is
3.

=head4 snappy

See also the C<compress> option. This option is provided only for
compatibility with Sereal V1.

If set, the main payload of the Sereal document will be compressed using
Google's Snappy algorithm. This can yield anywhere from no effect to
significant savings on output size at rather low run time cost. If in
doubt, test with your data whether this helps or not.

The decoder (version 0.04 and up) will know how to handle
Snappy-compressed Sereal documents transparently.

B<Note:> The C<snappy_incr> and C<snappy> options are identical in
Sereal protocol v2 and up (so by default). If using an older protocol
version (see C<protocol_version> and C<use_protocol_v1> options below)
to emit Sereal V1 documents, this emits non-incrementally decodable
documents. See C<snappy_incr> in those cases.

=head4 snappy_incr

See also the C<compress> option. This option is provided only for
compatibility with Sereal V1.

Same as the C<snappy> option for default operation (that is in Sereal v2
or up).

In Sereal V1, enables a version of the Snappy protocol which is suitable
for incremental parsing of packets. See also the C<snappy> option above
for more details.

=head4 snappy_threshold

See also the C<compress> option. This option is provided only for
compatibility with Sereal V1.

This option is a synonym for the C<compress_threshold> option, but only
if Snappy compression is enabled.

=head4 freeze_callbacks

This option was introduced in Sereal v2 and needs a Sereal v2 decoder.
It cannot be used when C<protocol_version> is set to 1; the encoder
throws an error because FREEZE/THAW tags require protocol version 2 or
later.

If this option is set, the encoder will check for and possibly invoke
the C<FREEZE> method on any object in the input data. An object that was
serialized using its C<FREEZE> method will have its corresponding
C<THAW> class method called during deserialization. The exact semantics
are documented below under L</"FREEZE/THAW CALLBACK MECHANISM">.

Do not modify the input graph while it is being encoded. The encoder may
throw an exception when it detects a callback changing a container being
traversed. It does not take a snapshot or promise to encode the original
values after such mutation. Callbacks reached through tied values and
nested references are subject to the same rule.

Tied containers are read through their tie methods. Each value is
fetched once per traversal occurrence; a scalar string may be captured
separately for deduplication so this does not invoke FETCH again.

Beware that using this functionality means a significant slowdown for
object serialization. Even when serializing objects without a C<FREEZE>
method, the additional method look up will cost a small amount of
runtime. Yes, C<Sereal::Encoder> is so fast that this may make a
difference.

=head4 no_bless_objects

If this option is set, then the encoder will serialize blessed
references without the bless information and provide plain data
structures instead.

See also the C<croak_on_bless> option above for more details.

=head4 undef_unknown

If set, unknown/unsupported data structures will be encoded as C<undef>
instead of throwing an exception.

Weak references to unsupported values are also replaced by C<undef>.

Mutually exclusive with C<stringify_unknown>. See also C<warn_unknown>
below.

=head4 stringify_unknown

If set, unknown/unsupported data structures will be stringified and
encoded as that string instead of throwing an exception. The
stringification may cause a warning to be emitted by perl.

Weak references to unsupported values are also replaced by their
stringified values. Overloaded stringification preserves the returned
string's UTF-8 flag.

Mutually exclusive with C<undef_unknown>. See also C<warn_unknown>
below.

=head4 warn_unknown

Only has an effect if C<undef_unknown> or C<stringify_unknown> are
enabled.

If set to a positive integer, any unknown/unsupported data structure
encountered will emit a warning. If set to a negative integer, it will
warn for unsupported data structures just the same as for a positive
value with one exception: For blessed, unsupported items that have
string overloading, we silently stringify without warning.

Unsupported-type exceptions and warnings include the class name of
blessed values, for example C<My::Class=CODE(0x...)>. Formatting the
diagnostic does not invoke overloaded stringification.

=head4 canonical

Enable all options which are related to producing canonical output, so
that two strucutures with similar contents produce the same serialized
form.

See the caveats elsewhere in this document about producing canonical
output.

Currently sets the default for the following parameters:
C<canonical_refs> and C<sort_keys>. If the option is explicitly set then
this setting is ignored. More options may be added in the future.

You are warned that use of this option may incur additional performance
penalties in a future release by enabling other options than those
listed here.

=head4 canonical_refs

Normally C<Sereal::Encoder> will ARRAYREF and HASHREF tags when the item
contains less than 16 items, and and is not referenced more than once.
This flag will override this optimization and use a standard REFN ARRAY
style tag output. This is primarily useful for producing canonical
output and for testing Sereal itself.

See L</CANONICAL REPRESENTATION> for why you might want to use this, and
for the various caveats involved.

=head4 sort_keys

Normally C<Sereal::Encoder> will output hashes in whatever order is
convenient, generally that used by perl to actually store the hash, or
whatever order was returned by a tied hash.

Encoding a hash that is not tied leaves the caller's C<each()> iterator
for that hash where it was, with or without this option, so a hash may
be encoded from inside an C<each()> loop over it.

If this option is enabled then the Encoder will sort the keys before
outputting them. It uses more memory, and is quite a bit slower than the
default.

Generally speaking this should mean that a hash and a copy should
produce the same output. Nevertheless the user is warned that Perl has a
way of "morphing" variables on use, and some of its rules are a little
arcane (for instance utf8 keys), and so two hashes that might appear to
be the same might still produce different output as far as Sereal is
concerned.

As of 3.006_007 (prerelease candidate for 3.007) the sort order has been
changed to the following: order by length of keys (in bytes) ascending,
then by byte order of the raw underlying string, then by utf8ness, with
non-utf8 first. This order was chosen because it is the most efficient
to implement, both in terms of memory and time. This sort order is
enabled when sort_keys is set to 1.

You may also produce output in Perl "cmp" order, by setting sort_keys to
2. And for backwards compatibility you may also produce output in
reverse Perl "cmp" order by setting sort_keys to 3. Prior to 3.006_007
this was the only sort order possible, although it was not explicitly
defined what it was.

Note that comparatively speaking both of the "cmp" sort orders are slow
and memory inefficient. Unless you have a really good reason stick to
the default which is fast and as lean as possible.

Unless you are concerned with "cross process canonical representation"
then it doesn't matter what option you choose.

See L</CANONICAL REPRESENTATION> for why you might want to use this, and
for the various caveats involved.

=head4 no_shared_hashkeys

When the C<no_shared_hashkeys> option is set to a true value, then the
encoder will disable the detection and elimination of repeated hash
keys. This only has an effect for serializing structures containing
hashes. By skipping the detection of repeated hash keys, performance
goes up a bit, but the size of the output can potentially be much
larger.

When callbacks run, the encoder retains cached key and class identities
so their addresses cannot be recycled as different C<COPY> targets. This
retains cache metadata rather than taking a snapshot of container
values.

Do not disable this unless you have a reason to.

=head4 dedupe_strings

If this is option is enabled/true then Sereal will use a hash to encode
duplicates of strings during serialization efficiently using (internal)
backreferences. This has a performance and memory penalty during
encoding so it defaults to off. On the other hand, data structures with
many duplicated strings will see a significant reduction in the size of
the encoded form. Currently only strings longer than 3 characters will
be deduped, however this may change in the future.

For tied scalars, deduplication uses a captured string value so that
later C<FETCH> calls cannot change the bytes or UTF-8 flag being
indexed.

Note that Sereal will perform certain types of deduping automatically
even without this option. In particular class names and hash keys (see
also the C<no_shared_hashkeys> setting) are deduped regardless of this
option. Only enable this if you have good reason to believe that there
are many duplicated strings as values in your data structure.

Use of this option does not require an upgraded decoder (this option was
added in Sereal::Encoder 0.32). The deduping is performed in such a way
that older decoders should handle it just fine. In other words, the
output of a Sereal B<decoder> should not depend on whether this option
was used during B<encoding>. See also below: I<aliased_dedupe_strings>.

=head4 aliased_dedupe_strings

This is an advanced option that should be used only after fully
understanding its ramifications.

This option enables a mode of operation that is similar to
I<dedupe_strings> and if both options are set, I<aliased_dedupe_strings>
takes precedence.

The behaviour of I<aliased_dedupe_strings> differs from
I<dedupe_strings> in that the duplicate occurrences of strings are
emitted as Perl language level B<aliases> instead of as Sereal-internal
backreferences. This means that using this option actually produces a
different output data structure when decoding. The upshot is that with
this option, the application using (decoding) the data may save a lot of
memory in some situations but at the cost of potential action at a
distance due to the aliasing.

I<Beware:> The test suite currently does not cover this option as well
as it probably should. Patches welcome.

Hash keys always use string or C<COPY> tags. A value can C<COPY> an
earlier key string, creating a value that subsequent equal values can
C<ALIAS>. Keys can also C<COPY> earlier value strings. Keys themselves
never become alias targets.

Scalar referents use C<COPY> for duplicate text: C<ALIAS> replaces an
array or hash value slot and cannot appear directly after C<REFN>.
Distinct scalar referents remain distinct; repeated references to the
same scalar still share that scalar. A string first emitted as a scalar
referent can be an alias target for a later array or hash value.

=head4 float_type

Selects floating-point storage for protocol v7. C<'std'>, the default,
uses portable IEEE formats. C<'native'> allows native extended-precision
storage on long-double Perl builds. On ordinary double and quadmath
builds, C<'native'> has no effect. Protocol versions 1 through 6 are
unaffected.

  my $encoder = Sereal::Encoder->new({ float_type => 'native' });

On long-double builds, C<'native'> cannot be combined with
C<use_standard_double>. See L</FLOATING-POINT INTEROPERABILITY> for
portability and precision considerations.

=head4 use_standard_double

Limits floating-point output to double precision (IEEE binary64), even
on Perl builds with extended precision. This option is off by default
and can lose precision. C<paranoid> enables it unless explicitly set
to false or C<float_type =E<gt> 'native'> is selected. It cannot be
combined with C<float_type =E<gt>
'native'> on a long-double build. See L</FLOATING-POINT
INTEROPERABILITY>.

=head4 protocol_version

Specifies the version of the Sereal protocol to emit. Valid are integers
between 1 and the current version. If not specified, the most recent
protocol version will be used. See also C<use_protocol_v1>:

It is strongly advised to use the latest protocol version outside of
migration periods.

=head4 use_protocol_v1

This option is deprecated in favour of the C<protocol_version> option
(see above).

If set, the encoder will emit Sereal documents following protocol
version 1. This is strongly discouraged except for temporary
compatibility/migration purposes.

=head3 Security and Policy Related Options

These options control packet authentication, callback permissions, and
configuration errors. See L</SECURITY> for security considerations.

=head4 checksum_key

A 16-byte key used to authenticate output. If omitted, the configured
default key is used; explicit C<undef> suppresses that default. See
L</CHECKSUM CONFIGURATION> for package and environment defaults.

Checksums require protocol version 6 or later. Select the algorithm with
C<checksum_mode>; the Decoder must use the same key. C<checksum_policy>
controls key requirements and key-length validation.

Supplying multiple key options warns if their values are identical and
throws an exception if they differ.

=head4 checksum_mode

Selects the checksum algorithm for protocol version 6 or later:

=over 4

=item * C<'none'> or C<0> - disable checksums, including a default key.

=item * C<'v1'> or C<1> - SipHash-2-4 with an 8-byte tag.

=item * C<'v2'> or C<2> - SipHash-2-4-128 with a 16-byte tag.

=item * C<'v3'> or C<3> - SipHash-3-6-128 with a 16-byte tag (the
default).

=back

Modes v1 through v3 require a key to emit checksums. Setting a mode
alone does not supply a key. If multiple options select a mode, the
Encoder warns and uses the highest numeric mode. See L</CHECKSUM
CONFIGURATION> for defaults.

=head4 checksum_policy

Controls whether encoding requires a checksum key and a minimum checksum
mode. The normal default is C<'verify-if-available'>; C<paranoid> defaults
to C<'require_key'>. Accepted values are:

=over 4

=item * C<'require_key'> - require a key and checksum every packet.
C<'require'> and C<'require_v1'> are aliases.

=item * C<'require_v2'> - require a key and C<checksum_mode> v2 or v3.

=item * C<'require_v3'> - require a key and C<checksum_mode> v3.

=item * C<'verify-if-available'>, C<'die'>, C<'allow_unsigned'>, C<'ignore'>,
C<'ignore-warn'> - allow encoding without a key. These names are shared
with Decoder, where they also control verification.

C<'allow_unsigned'> is an alias for C<'die'>. On the Decoder, it accepts
unsigned packets but strictly verifies checksums when present.

=back

Hyphens and underscores are interchangeable in every policy name, so
C<verify_if_available> and C<require-v2> work as well.

Construction fails if a required key is missing or the selected mode is
too low. C<'die'> and the C<'require'> policies require exactly 16 key
bytes; other policies pad or truncate keys with a warning. Encoder's
default checksum mode is v3.

With any policy, a configured key produces checksums unless
C<checksum_mode =E<gt> 'none'> disables them. The C<'require'> policies
reject that setting. Keys may be supplied explicitly or through the
L</Shared default key> configuration.

=head4 checksum_key_v1

Compatibility alias for C<checksum_key> with C<checksum_mode =E<gt>
'v1'>.

=head4 checksum_key_v2

Compatibility alias for C<checksum_key> with C<checksum_mode =E<gt>
'v2'>.

=head4 checksum_key_v3

Compatibility alias for C<checksum_key> with C<checksum_mode =E<gt>
'v3'>.

=head4 freeze_allow_classes

Restricts which classes may invoke C<FREEZE> and implies
C<freeze_callbacks>. Accepts an array reference of class names, a hash
reference with true values for allowed names, or a predicate C<<
$cb->($classname, $object) >> returning true to allow the call. Without
this option, all classes are allowed.

Classes without C<FREEZE> serialize normally. For a denied class, see
L</freeze_deny_action>. See L</FREEZE/THAW CALLBACK MECHANISM> for
callback behavior and input-mutation restrictions.

=head4 allow_classes

Restricts which class names the Encoder may serialize as objects. Accepts
an array reference of class names, a hash reference with true values for
allowed names, or a predicate C<< $cb->($classname) >> returning true to
allow the class. A denied class raises an exception before its C<FREEZE>
method can run. This applies to ordinary and frozen objects, including
regexps, which Encoder represents using the C<Regexp> class. With
C<no_bless_objects>, class names are not serialized and this filter has no
effect. C<freeze_allow_classes> can further restrict C<FREEZE> calls.

=head4 track_classes

Accepts a hash reference whose values are incremented for each ordinary or
frozen object tag emitted, keyed by class name. Repeated references to an
object do not add another count. The Encoder does not clear the hash between
calls; the caller can reset it or accumulate counts across packets. A failed
encode may leave partial counts in the hash.

=head4 freeze_deny_action

Action when C<freeze_allow_classes> denies a C<FREEZE> call: C<'croak'>
throws an exception (the default); C<'serialize'> serializes the object
normally without calling C<FREEZE>.

=head4 croak_on_bless

Rejects blessed references, including C<qr//> regular-expression
objects, with an exception. This option is off by default and takes
precedence over C<no_bless_objects>. For new code, use C<refuse_objects>
instead; C<croak_on_bless> remains for compatibility.

=head4 refuse_objects

Rejects blessed references before serializing them or calling C<FREEZE>,
except for a C<Regexp> object whose referent is actually a regexp. An
exempt regexp is serialized without calling C<FREEZE>. This is the Encoder
counterpart to Decoder's C<refuse_objects>. It takes precedence over
C<allow_classes> and C<no_bless_objects>. C<croak_on_bless> remains
available for existing code. C<paranoid> enables C<refuse_objects> unless
C<allow_classes> is defined.

=head4 max_recursion_depth

Maximum recursion depth, default 4096 on Cygwin and 8192 elsewhere. On
Windows the default, and the C<paranoid> default, are lowered to what
the stack of the thread creating the object can hold, so that a stock
C<perl.exe> with a 1 MB stack reports the depth error instead of
crashing. A limit set explicitly is used as given. The limit is
approximate and depends on the structures encountered. Deep recursion
can exhaust the C stack; raising this limit can cause a crash.

=head4 paranoid

An opt-in preset for encoding data whose object behavior or output policy
needs tighter control. It changes only defaults; explicit constructor
settings take precedence, including false and zero values where supported.

=over 4

=item * Authentication: C<checksum_policy> defaults to C<'require_key'>.
Construction requires C<checksum_key> or a configured default key, and
every packet carries a checksum. A package-level policy default cannot
silently weaken this rule. To permit unsigned output, explicitly set
C<checksum_policy =E<gt> 'allow_unsigned'>. With a key configured, the
Encoder still emits a checksum. To suppress a configured key as well, also
set C<checksum_mode =E<gt> 'none'>. C<checksum_mode =E<gt> 'none'> alone
conflicts with the paranoid checksum requirement.

=item * Objects: C<refuse_objects> is enabled unless C<allow_classes> is
defined. A real regexp in the canonical C<Regexp> class is exempt from
C<refuse_objects>. A defined C<allow_classes> list filters all serialized
object classes, including regexps; an empty list permits none. An allowed
class is not necessarily safe to encode.

=item * FREEZE: The preset does not enable callbacks. C<freeze_callbacks>
or C<freeze_allow_classes> explicitly enables C<FREEZE> support. The latter
also filters which classes may run it; C<allow_classes> is checked first.
Callbacks can run application code.

=item * Floats: C<use_standard_double> is enabled, so output uses at most
IEEE double precision. This may lose extended precision. Explicit
C<use_standard_double =E<gt> 0> restores wider output, which is portable
binary128 under protocol v7 with C<float_type =E<gt> 'std'>. Explicit
C<float_type =E<gt> 'native'> also overrides the preset and may use a
native representation on long-double Perls. Older protocols have their
own float portability limits.

=item * Depth and configuration: C<max_recursion_depth> defaults to 2048
and unknown constructor options are errors. Explicit
C<max_recursion_depth> and C<unknown_option_policy> settings override
these defaults. The recursion count is approximate and cannot guarantee
safety on every C stack.

=back

For example, an application that deliberately emits unsigned packets can
say:

  my $encoder = Sereal::Encoder->new({
      paranoid => 1,
      checksum_policy => 'allow_unsigned',
      checksum_mode => 'none',
  });

Encoding can still invoke application code through tied values and magic.
A checksum authenticates possession of a key, not the safety of the data
or its classes. Future releases may add restrictions to C<paranoid> when
needed for security; specify explicit options where the exact policy must
remain stable. See L</SECURITY>.

=head4 unknown_option_policy

Controls unrecognized constructor keys: C<'warn'> warns and continues
(the default), C<'die'> throws an exception, and C<'ignore'> ignores
them. Invalid policy values throw an exception.

C<SEREAL_UNKNOWN_OPTION_POLICY> and
C<SEREAL_ENCODER_UNKNOWN_OPTION_POLICY> initialize
C<$Sereal::UnknownOptionPolicy> and
C<$Sereal::Encoder::UnknownOptionPolicy> at module load if undefined. At
construction, the first defined value wins: the option, the
Encoder-specific package variable, then the shared package variable.
Otherwise C<'warn'> is used.

=head1 INSTANCE METHODS

=head2 encode

Given a Perl data structure, serializes that data structure and returns a
binary string that can be turned back into the original data structure by
L<Sereal::Decoder>. The method expects a data structure to serialize as first
argument, optionally followed by a header data structure.

A header is intended for embedding small amounts of meta data, such as routing
information, in a document that allows users to avoid deserializing main body
needlessly.

=head2 encode_to_file

    Sereal::Encoder->encode_to_file($file,$data,$append);
    $encoder->encode_to_file($file,$data,$append);

Encode the data specified and write it the named file.
If $append is true then the written data is appended to any
existing data, otherwise any existing data will be overwritten.
Dies if any errors occur during writing the encoded data.

=head1 EXPORTABLE FUNCTIONS

You can import these functions by name or call them with their full package
names, as shown below.

=head2 sereal_encode_with_object

The functional interface that is equivalent to using C<encode>. Takes an
encoder object reference as first argument, followed by a data structure
and optional header to serialize.

This functional interface is marginally faster than the OO interface
since it avoids method resolution overhead and, on sufficiently modern
Perl versions, can usually avoid subroutine call overhead.

=head2 encode_sereal

The functional interface that is equivalent to using C<new> and C<encode>.
Expects a data structure to serialize as first argument, optionally followed
by a hash reference of options (see documentation for C<new()>).

This function cannot be used for encoding a data structure with a header.
See C<encode_sereal_with_header_data>.

Each call creates a new encoder. Options you omit use the defaults set at
the time of the call. Changing a default does not change an existing
encoder object, including one passed to C<sereal_encode_with_object>.

This functional interface is significantly slower than the OO interface since
it cannot reuse the encoder object.

=head2 encode_sereal_with_header_data

The functional interface that is equivalent to using C<new> and C<encode>.
Expects a data structure and a header to serialize as first and second arguments,
optionally followed by a hash reference of options (see documentation for C<new()>).

Each call creates a new encoder. Options you omit use the defaults set at
the time of the call. Changing a default does not change an existing
encoder object, including one passed to C<sereal_encode_with_object>.

This functional interface is significantly slower than the OO interface since
it cannot reuse the encoder object.

=head2 prepare_checksum_key

  my $key16 = Sereal::Encoder::prepare_checksum_key($key);
  my $key16 = Sereal::Encoder::prepare_checksum_key($key, $opt_key);
  my $empty_key16 = Sereal::Encoder::prepare_checksum_key();

Converts the supplied strings into a 16-byte binary key. Use the result as
C<checksum_key> in both the encoder and decoder.

Both arguments default to C<''> (the empty string). Passing C<undef> also
means C<''>. The same arguments always produce the same key. Calling
C<prepare_checksum_key()> without arguments therefore returns a fixed key,
not a random one.

This function adjusts the key length. It does not make a weak key stronger
and should not be used to turn a password into a key. Arguments must contain
only byte values. A character above 255 causes an exception.

The normalization first computes SipHash-2-4-128 of C<'Out damned spot!'>
followed by C<$opt_key>, keyed by C<'Call me Ishmael.'>. It then uses that
result as the key to SipHash-2-4-128 of C<'Luke, I am your father.'> followed
by C<$key>.

=head2 siphash24, siphash24_128 and siphash36_128

  my $tag8  = Sereal::Encoder::siphash24($bytes, $key16);
  my $tag16 = Sereal::Encoder::siphash24_128($bytes, $key16);
  my $tag16 = Sereal::Encoder::siphash36_128($bytes, $key16);
  my $tag16_default = Sereal::Encoder::siphash36_128($bytes);

Computes a SipHash checksum of C<$bytes> and returns it as a binary string.
C<siphash24()> returns 8 bytes. C<siphash24_128()> and C<siphash36_128()>
each return 16 bytes.

If you omit C<$key16>, the key is C<"\0" x 16> (16 zero bytes). These
functions do not use C<DefaultKey>. Passing C<undef> or a key of any length
other than 16 bytes causes an exception. A character above 255 in the data
or key also causes an exception.

The function names identify the SipHash variants: SipHash-2-4,
SipHash-2-4-128, and SipHash-3-6-128. See the authors'
L<SipHash variant documentation|https://github.com/veorq/SipHash#variants>
for the differences between them.

=head1 FLOATING-POINT INTEROPERABILITY

=head2 Perl builds and numeric formats

Most Perl builds store floating-point numbers as C<double>, normally IEEE
754 binary64. Long-double and quadmath builds support greater precision or
range. Quadmath uses IEEE binary128; C<long double> varies by platform.
Perl's C<Config> module reports its internal floating-point type (NV) in
C<$Config{nvtype}>. Platforms can also differ in byte order.

Encoding and decoding make separate decisions. The encoder starts with its
local NV type and chooses the representation to emit. The decoder decides
whether to accept that representation, then converts it to its own NV type.
Encoder options control the stored representation; they cannot increase the
receiving Perl's precision or range.

=head2 Encoding protocol v7

By default, protocol v7 writes little-endian IEEE binary32, binary64, or
binary128 values, using the smallest format that preserves the value.
This applies to ordinary double, long-double, and quadmath builds; no
option is needed to produce portable output.

Binary128 preserves finite double, x87 extended, and quadmath values.
Some IBM double-double values require rounding to fit binary128. NaN
payload bits are not preserved. A reader with less precision or range may
also lose information when converting the stored value to its own NV type.

Use C<use_standard_double> if output must be limited to double precision.
This can lose precision on long-double and quadmath builds.

=head2 Encoding native long doubles

On a long-double build, C<float_type =E<gt> 'native'> allows extended values
to use the native representation. Choose this when native value fidelity
matters more than portability. Ordinary double and quadmath builds are
unaffected by this setting.

The encoded document includes data on the long double's native format, byte
order, and storage size so a decoder can reject obviously incompatible data.

The encoder clears unused padding bytes in known layouts. For an unknown
layout it stores the native bytes as they are, so padding may contain
unrelated process memory, so the use of the native format is potentially risky
on some platforms.  Such data requires a matching Perl build and ABI
(native memory layout), and C<allow_unknown_long_double =E<gt> 1> on the
decoder.  Only same-build value round trips are guaranteed for unknown layouts.

=head2 Encoding protocol versions 1 through 6

These versions retain their historical behavior: floating-point values use
native byte order, and extended values can depend on the producer's native
format and storage size. These properties are not identified in the document,
which limits portability between platforms.

Use protocol v7 for new data when readers support it. If protocol versions
1 through 6 are required, readers must know the producer's format and byte
order. The decoder's C<legacy_float_byteorder> option can correct a known
byte-order difference, but not a difference in native extended format.

=head1 PERFORMANCE

Generating a checksum adds CPU work proportional to the protected header
and encoded payload size. With compression, the checksum covers the
compressed payload. Cost depends on the selected SipHash variant and
packet size. See L<Sereal::Decoder/PERFORMANCE> for verification costs.

See L<Sereal::Performance> for detailed considerations on performance
tuning. Let it just be said that:

B<If you care about performance at all, then use
L</sereal_encode_with_object> or the OO interface instead of
L</encode_sereal>. It's a significant difference in performance if you
are serializing small data structures.>

The exact performance in time and space depends heavily on the data
structure to be serialized. Often there is a trade-off between space and
time. If in doubt, do your own testing and most importantly ALWAYS TEST
WITH REAL DATA. If you care purely about speed at the expense of output
size, you can use the C<no_shared_hashkeys> option for a small speed-up.
If you need smaller output at the cost of higher CPU load and more
memory used during encoding/decoding, try the C<dedupe_strings> option
and enable Snappy compression.

For ready-made comparison scripts, see the F<author_tools/bench.pl> and
F<author_tools/dbench.pl> programs that are part of this distribution.
Suffice to say that this library is easily competitive in both time and
space efficiency with the best alternatives.

=head1 FREEZE/THAW CALLBACK MECHANISM

Some objects do not lend themselves naturally to naive perl
datastructure level serialization. For instance XS code might use a
hidden structure that would not get serialized, or an object may contain
volatile data like a filehandle that would not be reconstituted
properly. To support cases like this C<Sereal> supports a FREEZE and
THAW api. When objects are serialized their FREEZE method is asked for a
replacement representation, and when objects are deserialized their THAW
method is asked to convert that replacement back to something useful.

This mechanism is enabled using the C<freeze_callbacks> option of the encoder.
It is inspired by the equivalent mechanism in L<CBOR::XS>. The general mechanism
is documented in the I<A GENERIC OBJECT SERIALIATION PROTOCOL> section of
L<Types::Serialiser>. Similar to CBOR using C<CBOR>, Sereal uses the string
C<Sereal> as a serializer identifier for the callbacks.

Here is a contrived example of a class implementing the C<FREEZE> / C<THAW> mechanism.

  package
    File;

  use Moo;

  has 'path' => (is => 'ro');
  has 'fh' => (is => 'rw');

  # open file handle if necessary and return it
  sub get_fh {
    my $self = shift;
    # This could also be done with fancier Moo(se) syntax
    my $fh = $self->fh;
    if (not $fh) {
      open $fh, "<", $self->path or die $!;
      $self->fh($fh);
    }
    return $fh;
  }

  sub FREEZE {
    my ($self, $serializer) = @_;
    # Could switch on $serializer here: JSON, CBOR, Sereal, ...
    # But this case is so simple that it will work with ALL of them.
    # Do not try to serialize our file handle! Path will be enough
    # to recreate.
    return $self->path;
  }

  sub THAW {
    my ($class, $serializer, $data) = @_;
    # Turn back into object.
    return $class->new(path => $data);
  }

Why is the C<FREEZE>/C<THAW> mechanism important here? Our contrived C<File>
class may contain a file handle which can't be serialized. So C<FREEZE> not
only returns just the path (which is more compact than encoding the actual
object contents), but it strips the file handle which can be lazily reopened
on the other side of the serialization/deserialization pipe.
But this example also shows that a naive implementation can easily end up
with subtle bugs. A file handle itself has state (position in file, etc).
Thus the deserialization in the above example won't accurately reproduce
the original state. It can't, of course, if it's deserialized in a different
environment anyway.

The encoder retains the object and the selected C<FREEZE> method across a
C<freeze_allow_classes> predicate and the subsequent callback. Replacing the
method in the predicate affects later invocations. Do not modify the input
graph during encoding; see L</freeze_callbacks> for traversal restrictions.

=head1 THREAD-SAFETY

C<Sereal::Encoder> is thread-safe on Perl 5.14 and higher. This means
"thread-safe" in the sense that if you create a new thread, all
C<Sereal::Encoder> objects will become a reference to undef in the new
thread. This might change in a future release to become a full clone
of the encoder object.

=head1 CANONICAL REPRESENTATION

You might want to compare two data structures by comparing their serialized
byte strings.  For that to work reliably the serialization must take extra
steps to ensure that identical data structures are encoded into identical
serialized byte strings (a so-called "canonical representation").

Unfortunately in Perl there is no such thing as a "canonical representation".
Most people are interested in "structural equivalence" but even that is less
well defined than most people think. For instance in the following example:

    my $array1= [ 0, 0 ];
    my $array2= do {
        my $zero= 0;
        sub{ \@_ }->($zero,$zero);
    };

the question of whether C<$array1> is structurally equivalent to C<$array2>
is a subjective one. Sereal for instance would B<NOT> consider them
equivalent but C<Test::Deep> would.  There are many examples of this in
Perl. Simply stringifying a number technically changes the scalar. Storable
would notice this, but Sereal generally would not.

Despite this as of 3.002 the Sereal encoder supports a "canonical" option
which will make a "best effort" attempt at producing a canonical
representation of a data structure.  This mode is actually a combination of
several other modes which may also be enabled independently, and as and when
we add new options to the encoder that would assist in this regard then
the C<canonical> will also enable them. These options may come with a
performance penalty so care should be taken to read the Changes file and
test the performance implications when upgrading a system that uses this
option.

It is important to note that using canonical representation to determine
if two data structures are different is subject to false-positives. If
two Sereal encodings are identical you can generally assume that the
two data structures are functionally equivalent from the point of view of
normal Perl code (XS code might disagree). However if two Sereal
encodings differ the data structures may actually be functionally
equivalent.  In practice it seems the the false-positive rate is low,
but your milage may vary.

Some of the issues with producing a true canonical representation are
outlined below:

=over 4

=item Sereal doesn't order the hash keys by default.

This can be enabled via the C<sort_keys>, which is itself enabled by
C<canonical> option.

=item Sereal output is sensitive to refcounts

This can be somewhat mitigated by the use of C<canonical_refs>, see above.

=item There are multiple valid Sereal documents that you can produce for the same Perl data structure.

Just L<sorting hash keys|/sort_keys> is not enough.  Some of the reasons
are outlined below. These issues are especially relevant when considering
language interoperability.

=over 4

=item PAD bytes

A trivial example is PAD bytes which
mean nothing and are skipped. They mostly exist for encoder optimizations to
prevent certain nasty backtracking situations from becoming O(n) at the cost of
one byte of output. An explicit canonical mode would have to outlaw them (or
add more of them) and thus require a much more complicated implementation of
refcount/weakref handing in the encoder while at the same time causing some
operations to go from O(1) to a full memcpy of everything after the point of
where we backtracked to. Nasty.

=item COPY tag

Another example is COPY. The COPY tag indicates that the next element is an
identical copy of a previous element (which is itself forbidden from including
COPY's other than for class names). COPY is purely internal. The Perl/XS
implementation uses it to share hash keys and class names. One could use it for
other strings (theoretically), but doesn't for time-efficiency reasons. We'd
have to outlaw the use of this (significant) optimization of canonicalization.

=item REF representation

Sereal represents a reference to an array as a sequence of
tags which, in its simplest form, reads I<REF, ARRAY $array_length TAG1 TAG2 ...>.
The separation of "REF" and "ARRAY" is necessary to properly implement all of
Perl's referencing and aliasing semantics correctly. Quite frequently, however,
your array is only referenced once and plainly so. If it's also at most 15 elements
long, Sereal optimizes all of the "REF" and "ARRAY" tags, as well as the length
into a special one byte ARRAYREF tag. This is a very significant optimization
for common cases. This, however, does mean that most arrays up to 15 elements
could be represented in two different, yet perfectly valid forms. ARRAYREF would
have to be outlawed for a properly canonical form. The exact same logic
applies to HASH vs. HASHREF. This behavior can be overridden by the
C<canonical_refs> option, which disables use of HASHREF and ARRAYREF.

=item Numeric representation

Similar to how Sereal can represent arrays and hashes in a full and a compact
form. For small integers (between -16 and +15 inclusive), Sereal emits only
one byte including the encoding of the type of data. For larger integers,
it can use either variants (positive only) or zigzag encoding, which can also
represent negative numbers. For a canonical mode, the space optimizations
would have to be turned off and it would have to be explicitly specified
whether variant or zigzag encoding is to be used for encoding positive
integers.

Perl may choose to retain multiple representations of a scalar. Specifically,
it can convert integers, floating point numbers, and strings on the fly and
will aggressively cache the results. Normally, it remembers which of the
representations can be considered canonical, that means, which can be used
to recreate the others reliably. For example, C<0> and C<"0">
can both be considered canonical since they naturally transform into each
other. Beyond intrinsic ambiguity, there are ways to
trick Perl into allowing a single scalar to have distinct string, integer,
and floating point representations that are all flagged as canonical, but can't
be transformed into each other. These are the so-called dualvars. Sereal
cannot represent dualvars (and that's a good thing).

Floating point values can appear to be the same but serialize to different byte
strings due to insignificant 'noise' in the floating point representation. Sereal
supports different floating point precisions and will generally choose the most
compact that can represent your floating point number correctly.

=back

There's also a few cases where Sereal will produce different documents
for values that you might think are the same thing, because if you
e.g. compared them with C<eq> or C<==> in perl itself would think they
were equivalent. However for the purposes of serialization they're not
the same value.

A good example of these cases is where L<Test::Deep> and Sereal's
canonical mode differ. We have tests for some of these cases in
F<t/030_canonical_vs_test_deep.t>. Here's the issues we've noticed so
far:

=over 4

=item Sereal considers ASCII strings with the UTF-8 flag to be different from the same string without the UTF-8 flag

Consider:

    my $language_code = "en";

v.s.:

    my $language_code = "en";
    utf8::upgrade($en);

Sereal's canonical mode will encode these strings differently, as it
should, since the UTF-8 flag will be passed along on interpolation.

But this can be confusing if you're just getting some user-supplied
ASCII strings that you may inadvertently toggle the UTF-8 flag on,
e.g. because you're comparing an ASCII value in a database to a value
submitted in a UTF-8 web form.

=item Sereal will encode strings that look like numbers as strings, unless they've been used in numeric context

I.e. these values will be encoded differently, respectively:

    my $IV_x = "12345";
    my $IV_y = "12345" + 0;
    my $NV_x = "12.345";
    my $NV_y = "12.345" + 0;

But as noted above something like Test::Deep will consider these to be
the same thing.

=back

We might produce certain aggressive flags to the canonical mode in the
future to deal with this. For the cases noted above some combination
of turning the UTF-8 flag on on all strings, or stripping it from
strings that have it but are ASCII-only would "work", similarly we
could scan strings to see if they match C<looks_like_number()> and if
so numify them.

This would produce output that either would be a lot bigger (having to
encode all numbers as strings), or would be more expensive to generate
(having to scan strings for numeric or non-ASCII context), and for
some cases like the UTF-8 flag munging wouldn't be suitable for
general use outside of canonicialization.

=back

Often, people don't actually care about "canonical" in the strict sense
required for real I<identity> checking. They just require a best-effort sort of
thing for caching. But it's a slippery slope!

In a nutshell, the C<canonical> option may be sufficient for an application
which is simply serializing a cache key, and thus there's little harm in an
occasional false-negative, but think carefully before applying Sereal in other
use-cases.

=head1 REGULAR EXPRESSIONS

Regexp serialization preserves C</m>, C</s>, C</i>, C</x>, C</xx>, C</p>,
C</n> and the character set modes C</d>, C</l>, C</u>, C</a> and C</aa>.
The default C</d> mode is implicit in the serialized modifier string.
This applies to every Sereal protocol version.

The receiving Decoder must support these modifiers. In particular, C</n>
requires Perl 5.22 or later and C</xx> requires Perl 5.26 or later. Older
Sereal decoders may discard C</xx> semantics or reject other modifiers even
on a sufficiently new Perl. Upgrade the Decoder before emitting these
regexps. See L<Sereal::Decoder/REGULAR EXPRESSIONS> for portability limits.

=head1 KNOWN ISSUES

=over 4

=item Strings Or Numbers

Perl does not make a strong distinction between strings and numbers, and from
an internal point of view it can be difficult to tell what the "right"
representation is for a given variable.

Sereal tries to not be lossy. So if it detects that the string value of a var,
and the numeric value are different it will generally round trip the *string*
value. This means that "special" strings often used in Perl function returns,
like "0 but true", and "0e0", will round trip in a way that their normal Perl
semantics are preserved. However this also means that "non canonical" values,
like " 100 ", which will numify as 100 without warnings, will round trip as
their string values.

Perl also has some operators, the binary operators, ^, | and &, which do different
things depending on whether their arguments had been used in numeric context as
the following examples show:

    perl -le'my $x="1"; $i=int($x); print unpack "H*", $x ^ "1"'
    30

    perl -le'my $x="1"; print unpack "H*", $x ^ "1"'
    00

    perl -le'my $x=" 1 "; $i=int($x); print unpack "H*", $x ^ "1"'
    30

    perl -le'my $x=" 1 "; print unpack "H*", $x ^ "1"'
    113120

Sereal currently cannot round trip this property properly.

An extreme case of this problem is that of "dualvars", which can be created using
the Scalar::Util::dualvar() function. This function allows one to create variables
which have string and integer values which are completely unrelated to each other.
Sereal currently will choose the *string* value when it detects these items.

It is possible that a future release of the protocol will fix these issues.

=item Booleans

As of Perl 5.36 and protocol version 5 Sereal now supports booleans. The new
tags SRL_HDR_YES and SRL_HDR_NO now represent perl bools, the old special
variables that SRL_HDR_TRUE and SRL_HDR_FALSE may still be generated, but beyond
being readonly these are equivalent to SRL_HDR_YES and SRL_HDR_NO.

=back

=head1 CHECKSUM CONFIGURATION

For per-object settings, see L</checksum_key>, L</checksum_mode>, and
L</checksum_policy>. Package and environment defaults are described
below.

=head2 Shared default key

If you do not pass a checksum key option, the Encoder uses
C<$Sereal::Encoder::DefaultKey>. If that is undefined, it uses
C<$Sereal::DefaultKey>, which is shared with the Decoder. Both variables
hold key bytes, not hexadecimal text.

A checksum key option overrides both defaults. Passing C<undef> as that
option prevents the Encoder from using either default. An Encoder can have
only one key. Checksums require protocol version 6 or later.

The first load of either module initializes C<$Sereal::DefaultKey> from
C<SEREAL_DEFAULT_KEY>, unless code has already set the package variable.
Exactly 32 hexadecimal characters are decoded to 16 bytes. Other input
is normalized with C<prepare_checksum_key()> and a warning that omits
the secret. The Encoder-specific C<SEREAL_ENCODER_DEFAULT_KEY>
initializes C<$Sereal::Encoder::DefaultKey> the same way. The
constructor key options take precedence over the Encoder-specific
default, which takes precedence over the shared default. Loading the
other module does not reset either default. Normalization does not make
a weak key stronger.

  local $Sereal::DefaultKey = $key16;
  my $encoder = Sereal::Encoder->new({ checksum_policy => 'require_key' });

The Encoder copies the default key when you create an object. Changing the
default later does not change that object's key. This also applies to
objects kept in the Sereal wrapper's cache.

Setting C<$Sereal::DefaultKey> to C<undef> removes the shared default.
C<$Sereal::Encoder::DefaultKey> still applies if it is defined. To create an
object without either default key, pass C<checksum_key =E<gt> undef>.

Environment variables are read when the module loads. To change a default
after that, set the Perl package variable.

=head2 Default mode

C<SEREAL_CHECKSUM_MODE> sets the shared default for new Encoder objects.
C<SEREAL_ENCODER_CHECKSUM_MODE> sets the Encoder-specific default. These
initialize C<$Sereal::ChecksumMode> and
C<$Sereal::Encoder::ChecksumMode> at module startup when those variables
are not already defined. The constructor option takes precedence over
the Encoder-specific package variable, which takes precedence over the
shared package variable. Without a configured mode, Encoder defaults to
C<'v3'>.

=head2 Default policy

C<SEREAL_CHECKSUM_POLICY> sets the shared default.
C<SEREAL_ENCODER_CHECKSUM_POLICY> sets the Encoder-specific default. At
module startup they initialize C<$Sereal::ChecksumPolicy> and
C<$Sereal::Encoder::ChecksumPolicy> when those variables are undefined.
The constructor option overrides the Encoder-specific package variable,
which overrides the shared package variable. If none is defined, the
ordinary policy is C<'verify-if-available'>. C<paranoid> uses
C<'require_key'> unless an explicit constructor policy is supplied, even
when a package policy default exists. Invalid values cause construction
to fail. Existing objects and recursive clones retain their configured
policy.

=head1 SECURITY

Encoding can invoke application code through C<FREEZE> callbacks, tied
values, and magic. The callback controls above govern when those methods
run; encoding does not make their side effects safe.

Protocol version 6 and later can carry a keyed SipHash checksum over the
packet header and encoded payload, including compression framing.
Configure C<checksum_key> and select the algorithm with
C<checksum_mode>. C<checksum_policy =E<gt> 'require_key'> requires a
configured key and ensures that every packet this Encoder emits has a
checksum. Without a key, packets are not authenticated by Sereal.

The receiving Decoder must have the matching key and enforce
verification. Use its C<'require_key'> policy when unsigned packets must
be rejected; C<'die'> still accepts unsigned packets. A checksum does
not encrypt the packet, prevent replay, or establish that a key holder
is trustworthy. See L<Sereal::Decoder/ROBUSTNESS> for decoder limits and
object handling controls.

The project-wide security policy and private reporting instructions are
at L<https://github.com/Sereal/Sereal/security/policy>. Report suspected
vulnerabilities through
L<https://github.com/Sereal/Sereal/security/advisories/new>.

=head1 DEVELOPMENT TESTING

The Git repository includes an ASan and libFuzzer harness for
L<Sereal::Decoder> in F<Perl/author_tools/fuzz_decoder>. It uses Encoder
to generate seed packets and builds Decoder with sanitizer and coverage
instrumentation. It is a repository development tool, distributed separately
from the CPAN modules, and is not run by C<make test>.

See the L<harness README|https://github.com/Sereal/Sereal/tree/main/Perl/author_tools/fuzz_decoder>
for requirements and build and run instructions.

=head1 BUGS, CONTACT AND SUPPORT

For reporting bugs, please use the github bug tracker at
L<http://github.com/Sereal/Sereal/issues>.

For support and discussion of Sereal, there are two Google Groups:

Announcements around Sereal (extremely low volume):
L<https://groups.google.com/forum/?fromgroups#!forum/sereal-announce>

Sereal development list:
L<https://groups.google.com/forum/?fromgroups#!forum/sereal-dev>

=head1 AUTHORS AND CONTRIBUTORS

Yves Orton E<lt>demerphq@gmail.comE<gt>

Damian Gryski

Steffen Mueller E<lt>cpan@steffen-mueller.netE<gt>

Rafaël Garcia-Suarez

Ævar Arnfjörð Bjarmason E<lt>avar@cpan.orgE<gt>

Tim Bunce

Daniel Dragan E<lt>bulkdd@cpan.orgE<gt> (Windows support and bugfixes)

Zefram

Borislav Nikolov

Ivan Kruglov E<lt>ivan.kruglov@yahoo.comE<gt>

Some inspiration and code was taken from Marc Lehmann's
excellent L<JSON::XS> module due to obvious overlap in
problem domain. Thank you!

=head1 ACKNOWLEDGMENT

This module was originally developed for Booking.com.
With approval from Booking.com, this module was generalized
and published on CPAN, for which the authors would like to express
their gratitude.

=head1 COPYRIGHT AND LICENSE

Copyright (C) 2012, 2013, 2014 by Steffen Mueller
Copyright (C) 2012, 2013, 2014 by Yves Orton

The license for the code in this distribution is the following,
with the exceptions listed below:

This library is free software; you can redistribute it and/or modify
it under the same terms as Perl itself.

Except portions taken from Marc Lehmann's code for the JSON::XS
module, which is licensed under the same terms as this module.

Also except the code for Snappy compression library, whose license
is reproduced below and which, to the best of our knowledge,
is compatible with this module's license. The license for the
enclosed Snappy code is:

  Copyright 2011, Google Inc.
  All rights reserved.

  Redistribution and use in source and binary forms, with or without
  modification, are permitted provided that the following conditions are
  met:

    * Redistributions of source code must retain the above copyright
  notice, this list of conditions and the following disclaimer.
    * Redistributions in binary form must reproduce the above
  copyright notice, this list of conditions and the following disclaimer
  in the documentation and/or other materials provided with the
  distribution.
    * Neither the name of Google Inc. nor the names of its
  contributors may be used to endorse or promote products derived from
  this software without specific prior written permission.

  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
  "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
  LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
  A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
  OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
  SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
  LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
  DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
  THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
  (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
  OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

=cut
