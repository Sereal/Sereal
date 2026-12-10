package Sereal::Splitter;

=head1 NAME

Sereal::Splitter - splits a Sereal blob in chunks of roughly the same size

=head1 SYNOPSIS

  use Sereal::Splitter qw(SRL_ZSTD create_header_data_template);

  my $splitter = Sereal::Splitter->new(
    { input => $data, chunk_size => 1, compress => SRL_ZSTD,
      header_data_template => create_header_data_template(
        { date => time(), elements_count => '__$CNT__' }
      )
    }
  );
  while (defined( my $chunk = $splitter->next_chunk())) {
    # do stuff with $chunk;
  }

=head1 DESCRIPTION

Input containing the diagnostic C<UNDEF_DEADLY> tag (C<EXTEND 0xff>) is
rejected: it is intended primarily for decoder tests, and a compliant encoder
must never emit that tag in a chunk. The same bytes inside a string payload
remain ordinary data.

This library implements an efficient way of splitting a Sereal blob into
smaller chunks. It accepts documents whose root is an unblessed array
reference, like this:

  [ $element_1, $element_2, ..., $element_n ]

In the future, it may also work with HashRefs.

The input may use Sereal protocol versions 1 through 7, and may
be compressed with Snappy, Zlib or Zstd. Each chunk has the protocol version
of the input (at least 3), since chunk bodies are copied from it.

Native C<LONG_DOUBLE> payloads require a compatible platform layout.
Protocol 7 layout declarations are validated before splitting.

Each chunk can be decoded independently. When a reference crosses a chunk
boundary, the new chunk gets its own copy of the referenced value. A later
object can bless an earlier array slot or referent. The splitter keeps the
affected elements together, even if their chunk exceeds C<chunk_size>. Weak
references are likewise kept with owners that keep their referents alive. An
input with references back to its top-level array is returned as one chunk
so those references still point to the root.

On encountering the first tracked tag, the splitter scans the document once
to locate object definitions and references that constrain chunk boundaries.
It performs this scan without decoding values or invoking object callbacks.

COPY targets may be strings or self-contained scalar values. Compound and
indirect COPY targets are currently unsupported and raise an exception, even
when the input is valid Sereal. This transformer does not provide the full
malformed-input validation of L<Sereal::Decoder>.

Native splitter objects are not cloned into child ithreads. Create a separate
splitter in each thread.

=head1 CONSTRUCTOR

=head2 new

Takes a HashRef with options:

=head3 input

Mandatory, String, the Sereal blob to split

=head3 chunk_size

Mandatory, positive Int, the approximate size of the B<uncompressed> chunk

=head3 compress

Optional, Int, one of SRL_UNCOMPRESSED, SRL_SNAPPY, SRL_ZLIB or SRL_ZSTD. These
constants can be exported at use time. If set, indicates how chunks must be
compressed. Defaults to SRL_UNCOMPRESSED. A chunk that does not get smaller is
left uncompressed. Zstd compression makes chunks protocol version 4 at least.

=head3 compress_level

Optional, Int, the compression level. Defaults to the zlib default for
SRL_ZLIB and to 3 for SRL_ZSTD, like L<Sereal::Encoder>.

=head3 max_recursion_depth

Optional, positive Int, how deeply nested an element may be, counting the
references that the splitter has to follow. Defaults to 10000; deeper input
is rejected.

=head3 checksum_policy, checksum_key, checksum_mode, checksum_key_v1, checksum_key_v2, checksum_key_v3

Optional. These control how a checksummed (protocol version 6 or 7) input is
authenticated. They accept the same values and follow the same defaults as
L<Sereal::Decoder>, including its package defaults, the shared C<$Sereal::*>
defaults, and the corresponding environment variables. Chunks carry no
checksum.

=head3 header_data_template

Optional, Str, the header_data to inject in each chunk. This header_data can
contain special scalar values, that will be replaced by values. Special scalar values are:

=over

=item '__$CNT__'

This will be replaced by the number of elements that the chunks contains. It
must be encoded as SHORT_BINARY_08. It'll be replaced by a VARINT.

Only the first literal placeholder is replaced. Bytes embedded inside a
longer string are ordinary data.

A manually constructed template must not reference that placeholder from a
hash key, class name or regexp field that requires a string: replacement
changes its type to an integer. Such templates raise an exception.

=back

To make things easier, you can use C<create_header_data_template> (see below)
to create it for you.

=head1 METHODS

=head2 next_chunk

returns the next chunk as a String, or Undef if it was the last chunk

If this method throws an exception, discard the splitter. Further calls
raise an exception rather than continuing from partially consumed input.

=cut

use strict;
use warnings;
use Carp;

our $VERSION    = '7.013';
our $XS_VERSION = $VERSION; $VERSION = eval $VERSION;

use constant SRL_UNCOMPRESSED => 0;
use constant SRL_SNAPPY       => 1;
use constant SRL_ZLIB         => 2;
use constant SRL_ZSTD         => 3;

use Exporter 'import';
our @EXPORT_OK = qw(
    SRL_UNCOMPRESSED
    SRL_SNAPPY
    SRL_ZLIB
    SRL_ZSTD
    create_header_data_template
);
our %EXPORT_TAGS = ( all => \@EXPORT_OK );

=head1 EXPORTED FUNCTIONS

=head2 create_header_data_template

Given a structure, returns a length-prefixed Sereal header suffix, including
its bitfield, for the C<header_data_template> constructor option.

An optional second argument selects the protocol version used to encode the
header. Match it to the chunk's output protocol: the input version, raised
to at least 3, or at least 4 when using Zstd compression. For example, use
version 3 for a protocol 1 input with uncompressed chunks. Protocol 1 cannot
encode user headers.

The header must not use tags newer than the chunk protocol. Pass the output
protocol explicitly when it is older than the Encoder default, particularly
for values such as integers below -16 or v-strings whose encoding differs
between protocols.

This function loads C<Sereal::Encoder> if it's not already loaded.

=head1 BUGS, CONTACT AND SUPPORT

Please report bugs and ask questions on GitHub, at
L<https://github.com/Sereal/Sereal/issues>.

Please report security problems privately, at
L<https://github.com/Sereal/Sereal/security/advisories/new>.

=cut

sub create_header_data_template {
    require Sereal::Encoder;
    require Sereal::Encoder::Constants;
    my ( $struct, $protocol_version ) = @_;
    my $blob = Sereal::Encoder::encode_sereal_with_header_data(
        1, $struct,
        defined $protocol_version ? { protocol_version => $protocol_version } : () );

    # Extract the length-prefixed header suffix. The Encoder can append a
    # checksum envelope before the dummy body when a default key is set.
    my $start = Sereal::Encoder::Constants::SRL_MAGIC_STRLEN() + 1;
    my $pos   = $start;
    my ( $length, $shift ) = ( 0, 0 );
    while (1) {
        my $byte = ord substr( $blob, $pos++, 1 );
        $length |= ( $byte & 127 ) << $shift;
        last unless $byte & 128;
        $shift += 7;
    }
    return substr( $blob, $start, $pos - $start + $length );
}

sub new {
    my ( $class, $args ) = @_;
    $class->new_xs($args);
}

sub CLONE_SKIP { 1 }

use XSLoader;

XSLoader::load( __PACKAGE__, $XS_VERSION );

1;
