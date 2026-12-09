package Sereal::Merger;
use 5.008;
use strict;
use warnings;
use Carp qw/croak/;
use XSLoader;

our $VERSION    = '7.012';
our $XS_VERSION = $VERSION; $VERSION = eval $VERSION;

# not for public consumption, just for testing.
( my $num_version = $VERSION ) =~ s/_//;
my $TestCompat = [ map sprintf( "%.2f", $_ / 100 ), reverse( 300 .. int( $num_version * 100 ) ) ]; # compat with 3.00 to ...
sub _test_compat { return ( @$TestCompat, $VERSION ) }

# Make sure these constants in sync with C code.
use constant SRL_TOP_LEVEL_SCALAR => 0;
use constant SRL_TOP_LEVEL_ARRAY  => 1;
use constant SRL_TOP_LEVEL_HASH   => 2;

use constant SRL_UNCOMPRESSED => 0;
use constant SRL_SNAPPY       => 1;
use constant SRL_ZLIB         => 2;
use constant SRL_ZSTD         => 3;

use Exporter 'import';
our @EXPORT_OK = qw(
    SRL_TOP_LEVEL_SCALAR
    SRL_TOP_LEVEL_ARRAY
    SRL_TOP_LEVEL_HASH
    SRL_UNCOMPRESSED
    SRL_SNAPPY
    SRL_ZLIB
    SRL_ZSTD
);

our %EXPORT_TAGS = ( all => \@EXPORT_OK );

# export by default if run from command line
our @EXPORT = ( ( caller() )[1] eq '-e' ? @EXPORT_OK : () );

sub CLONE_SKIP { 1 }

XSLoader::load( __PACKAGE__, $XS_VERSION );

1;

__END__

=encoding utf8

=head1 NAME

Sereal::Merger - A tool to merge Sereal documents into single one

=head1 SYNOPSIS

    use Sereal::Merger;

    my $merger = Sereal::Merger->new({...options...});

    $merger->append($sereal_document);
    # or
    $merger->append_all(\@sereal_documents);

    my $out = $merger->finish();

=head1 DESCRIPTION

This library provides a way of merging multiple Sereal documents into one.

Input containing the diagnostic C<UNDEF_DEADLY> tag (C<EXTEND 0xff>) is
rejected: it is intended primarily for decoder tests, and a compliant encoder
must never emit that tag. The same bytes inside a string payload remain
ordinary data.

The merger emits protocol version 6 by default, and accepts input through
protocol version 7; see L</protocol_version>.

Input documents may use protocol versions 1 through 7, and may
be compressed with Snappy, Zlib or Zstd. Protocol version 6 and 7 documents may
carry a keyed checksum, which is verified according to the checksum options
below, exactly as L<Sereal::Decoder> does.

Native C<LONG_DOUBLE> payloads require a compatible platform layout.
Protocol 7 layout declarations are validated before merging.

=head1 CLASS METHODS

=head2 new

Constructor. Optionally takes a hash reference as first parameter. This hash
reference may contain any number of options that influence the behaviour of the
merger. The supported options and their defaults are listed below.

=head3 compress

If this option provided and true, compression of the document body is enabled.
Three compression techniques are supported and can be enabled by setting
C<compress> to the respective named constants (exportable from the
C<Sereal::Merger> module): Snappy (named constant: C<SRL_SNAPPY>, protocol
version 2 or later), Zlib
(C<SRL_ZLIB>, protocol version 3 or later) and Zstd (C<SRL_ZSTD>, protocol
version 4 or later). For your convenience, there is also a C<SRL_UNCOMPRESSED>
constant. A body that does not get smaller is left uncompressed.

=head3 compress_level

The Zlib or Zstd compression level. Defaults to the zlib default for
C<SRL_ZLIB> and to 3 for C<SRL_ZSTD>, like L<Sereal::Encoder>.

=head3 max_recursion_depth

C<Sereal::Merger> is recursive. If you pass it a Perl data structure
that is deeply nested, it will eventually exhaust the C stack. Therefore,
there is a limit on the depth of recursion that is accepted. It defaults
to 10000 nested calls. You may choose to override this value with the
C<max_recursion_depth> option. Beware that setting it too high can
cause hard crashes, so only do that if you B<KNOW> that it is safe to
do so.

Do note that the setting is somewhat approximate. Setting it to 10000 may break at
somewhere between 9997 and 10003 nested structures depending on their types.

=head3 dedupe_strings

If this is option is enabled/true then Sereal will use a hash to encode
duplicates of strings during merging. This has a performance and memory penalty
during merging so it defaults to off.  On the other hand, data structures with
many duplicated strings will see a significant reduction in the size of the
encoded form. Currently only strings whose encoded form exceeds 3 bytes,
including the tag and length prefix, are eligible for deduplication;
this threshold may change in the future. Tracked strings that can be referenced
remain separate, so deduplication preserves reference identity.

=head3 protocol_version

Specifies the version of the Sereal protocol to emit. Valid values are
integers from 1 through 6; the default is 6. Version 7 input is converted
to the selected output version, including converting portable floating-point
payloads to the legacy representation where necessary.

Input tags that the chosen version lacks are rewritten where an equivalent
exists: NEG_VARINT becomes ZIGZAG and v-strings lose their v-string magic
below version 6, YES and NO become TRUE and FALSE below version 5, and
CANONICAL_UNDEF becomes UNDEF below version 3. FLOAT_128 values cannot be
merged into output below version 5. Frozen objects require output version 2
or later.

=head3 checksum_policy, checksum_key, checksum_mode, checksum_key_v1, checksum_key_v2, checksum_key_v3

These control how checksummed (protocol version 6 or 7) input documents are
authenticated. They accept the same values and follow the same defaults as
L<Sereal::Decoder>, including its package defaults, the shared C<$Sereal::*>
defaults, and the corresponding environment variables. With the default
policy, a checksummed document is verified when a matching key is configured,
and merged unverified with a warning otherwise.

The merged output carries no checksum.

=head3 top_level_element

This option specifies what objects will be used as top level container for merged documents. The supported options are:

=over 4

SCALAR - a single-document mode, mostly used for testing purposes.
Append exactly one document before calling C<finish>.
Exported as SRL_TOP_LEVEL_SCALAR.

=back

=over 4

ARRAY - the default. The merged document decodes to an array containing
each appended document's root value.

Exported as SRL_TOP_LEVEL_ARRAY.

=back

The exported C<SRL_TOP_LEVEL_HASH> constant is reserved; selecting it throws
an exception because hash output is unsupported.

=head1 INSTANCE METHODS

=head2 append

Merge the supplied Sereal document. If it cannot be merged, the method throws
an exception and preserves the previously merged documents.

=head2 append_all

Call C<append> for each document in an array reference. If an element fails,
earlier successful appends remain available and merging can continue.
C<elements_merged> is a cumulative count: record it before C<append_all>,
then subtract that value from the count after failure to obtain the
zero-based index of the failing element in this batch.

=head2 finish

Return the merged Sereal document without consuming the current state.
Repeated calls return equivalent documents. In the default array mode,
further C<append> calls are allowed.

For output versions 2 through 6, an optional encoded header document
supplies the output user-header value. It must be uncompressed and carry no
checksum.
Encode that document using the same C<protocol_version> as the merger
(default 6), rather than the Encoder default of 7.

The complete output header must fit in the merger's 1,024-byte reserved
space. The serialized body of the supplied header document may therefore
contain at most 1,016 bytes; larger headers raise an exception.

=head2 elements_merged

Return number of merged documents.

=head1 BUGS, CONTACT AND SUPPORT

For reporting bugs, please use the github bug tracker at
L<http://github.com/Sereal/Sereal/issues>.

For support and discussion of Sereal, there are two Google Groups:

Announcements around Sereal (extremely low volume):
L<https://groups.google.com/forum/?fromgroups#!forum/sereal-announce>

Sereal development list:
L<https://groups.google.com/forum/?fromgroups#!forum/sereal-dev>

=head1 AUTHORS AND CONTRIBUTORS

Ivan Kruglov E<lt>ivan.kruglov@yahoo.comE<gt>

Yves Orton E<lt>demerphq@gmail.comE<gt>

Damian Gryski

Steffen Mueller E<lt>cpan@steffen-mueller.netE<gt>

Rafaël Garcia-Suarez

Damien Krotkine

=head1 ACKNOWLEDGMENT

This module was originally developed for Booking.com.
With approval from Booking.com, this module was generalized
and published on CPAN, for which the authors would like to express
their gratitude.

=head1 COPYRIGHT AND LICENSE

Copyright (C) 2014, 2015 by Ivan Kruglov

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
