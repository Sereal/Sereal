#!perl
use strict;
use warnings;
use File::Spec;
use lib File::Spec->catdir(qw(t lib));

BEGIN { lib->import('lib') if !-d 't' }

use Test::More tests => 2;
use Sereal::Decoder;

# A Snappy stream that ends inside the offset of a copy element: header
# length 5, literal "\x64\x00", then a two-byte-offset copy of length 3
# with only its first offset byte (0x01). csnappy decodes the last bytes
# of its input from a 5-byte scratch buffer. Without the check, the
# missing offset byte came from the buffer's stale tail, here the 0x00
# the literal left behind, giving offset 1 and the valid body
# SHORT_BINARY_4 "\0\0\0\0" instead of an error.
my $snappy = pack 'H*', '050464000a01';
my $packet = "=\xF3rl\x23\x00" . chr( length $snappy ) . $snappy;

my $got = eval { Sereal::Decoder->new->decode($packet) };
ok( !defined $got, 'Snappy copy with a truncated offset is rejected' );
like( $@, qr/Snappy decompression .* failed/, 'reported as a Snappy error' );
