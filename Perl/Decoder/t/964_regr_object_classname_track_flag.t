#!perl
use strict;
use warnings;
use File::Spec;
use lib File::Spec->catdir(qw(t lib));

BEGIN { lib->import('lib') if !-d 't' }

use Test::More;
use Sereal::TestSet qw(Header varint);
use Sereal::Decoder;

# srl_read_object() previously did not mask SRL_HDR_TRACK_FLAG off the
# class name tag: SHORT_BINARY|TRACK_FLAG only worked because
# IS_SRL_HDR_SHORT_BINARY() ignored bit 7, while BINARY|TRACK_FLAG,
# STR_UTF8|TRACK_FLAG, and COPY|TRACK_FLAG were rejected.

my $dec = Sereal::Decoder->new;
my $H   = Header(4);

my @cases = (
    [ 'SHORT_BINARY|TRACK', $H . "\x2c" . chr( 0x63 | 0x80 ) . 'Foo' . "\x28\x2b\x00", 'Foo' ],
    [ 'BINARY|TRACK',       $H . "\x2c" . chr( 0x26 | 0x80 ) . "\x03Bar\x28\x2b\x00", 'Bar' ],
    [ 'STR_UTF8|TRACK',     $H . "\x2c" . chr( 0x27 | 0x80 ) . "\x03Baz\x28\x2b\x00", 'Baz' ],
    [ 'COPY|TRACK',         $H . "\x42\x63Qux\x2c" . chr( 0x2f | 0x80 ) . "\x02\x28\x2b\x00", 'Qux' ],
);

for my $c (@cases) {
    my ( $label, $pkt, $expected ) = @$c;
    my $out = eval { $dec->decode($pkt) };
    is( $@, '', "$label decodes cleanly" );
    my $obj = ref($out) eq 'ARRAY' ? $out->[1] : $out;
    is( ref($obj), $expected, "$label blesses into expected class '$expected'" );
}

# Also check TRACK_FLAG on REGEXP modifiers still works properly.
{
    my $pkt = $H . "\x31\x63abc" . chr( 0x61 | 0x80 ) . "i";
    my $re  = eval { $dec->decode($pkt) };
    is( $@, '', 'tracked REGEXP modifiers decode cleanly' );
    ok( 'ABC' =~ $re, 'tracked REGEXP modifier /i takes effect' );
}

done_testing;
