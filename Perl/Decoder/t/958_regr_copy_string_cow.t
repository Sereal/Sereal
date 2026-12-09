#!perl
use strict;
use warnings;
use File::Spec;
use B ();

use lib File::Spec->catdir(qw(t lib));

BEGIN {
    lib->import('lib')
        if !-d 't';
}

use Sereal::TestSet qw(:all);
use Sereal::Decoder;
use Test::More;

# A COPY of a string used to rebuild the string from the packet bytes every
# time, so one large string repeated by many COPY tags cost its full size
# per COPY. Later COPYs of the same target now share a buffer through
# copy-on-write where perl supports it. These tests check that the decoded
# values are unaffected and, on copy-on-write perls, that they share.

my $BINARY   = chr(0x26);
my $STR_UTF8 = chr(0x27);
my $COPY     = chr(0x2f);

# B has SVf_IsCOW from 5.18, but copy-on-write is on by default only
# from 5.20, so check that a plain assignment shares.
my $can_cow = defined &B::SVf_IsCOW && do {
    my $orig = 'x' x 100;
    my $copy = $orig;
    B::svref_2object( \$copy )->FLAGS & B::SVf_IsCOW();
};

# REFN ARRAY(n) followed by the given items. Returns the packet and the
# body offset of the first item, which COPY tags use as their target.
sub array_packet {
    my ( $version, @items ) = @_;
    my $prefix = chr(0x28) . chr(0x2b) . varint( scalar @items );
    my $header = Header($version);
    my $offset = length($prefix) + ( $version >= 2 ? 1 : length $header );
    return ( $header . $prefix . join( '', @items ), $offset );
}

sub is_cow { $can_cow && ( B::svref_2object( \$_[0] )->FLAGS & B::SVf_IsCOW() ) ? 1 : 0 }

my $dec = Sereal::Decoder->new;
for my $version ( 1 .. 7 ) {
    my $big = 'x' x 2000;

    # One target copied more often than a buffer can count sharers.
    my $n = 600;
    my ( $packet, $ofs ) =
        array_packet( $version, $BINARY . varint( length $big ) . $big, ('') x $n );
    ( $packet, $ofs ) = array_packet(
        $version, $BINARY . varint( length $big ) . $big,
        map { $COPY . varint($_) } ($ofs) x $n
    );
    my $out = $dec->decode($packet);
    is( scalar @$out,                        $n + 1, "v$version: decoded every COPY" );
    is( scalar( grep { $_ ne $big } @$out ), 0, "v$version: every COPY has the target's value" );
    if ($can_cow) {
        is(
            scalar( grep { !is_cow($_) } @$out[ 2 .. $n ] ),
            0, "v$version: later COPYs share a buffer, also past 254 sharers"
        );
    }
    $out->[3] .= 'y';
    is( length $out->[3], 2001, "v$version: a COPY can be modified" );
    is(
        scalar( grep { $_ ne $big } @$out[ 0 .. 2, 4 .. $n ] ),
        0, "v$version: modifying one COPY leaves the others alone"
    );

    # UTF-8 and short strings, and two targets copied in turn.
    my $utf8  = "\x{263a}" x 700;
    my $bytes = $utf8;
    utf8::encode($bytes);
    ( undef, $ofs ) = array_packet( $version, ('') x 6 );
    my $first  = $STR_UTF8 . varint( length $bytes ) . $bytes;
    my $second = short_string('short');
    my $ofs2   = $ofs + length $first;
    ($packet) = array_packet(
        $version, $first, $second,
        map { $COPY . varint($_) } $ofs, $ofs2, $ofs, $ofs2
    );
    $out = $dec->decode($packet);
    is_deeply(
        $out, [ $utf8, 'short', $utf8, 'short', $utf8, 'short' ],
        "v$version: COPYs of two targets keep their own values"
    );
    ok( utf8::is_utf8( $out->[4] ), "v$version: a COPY of a UTF-8 string keeps its flag" );

    # The same decoder, with a different string at the same offset.
    my $other = 'z' x 2000;
    ( $packet, $ofs ) = array_packet( $version, ('') x 3 );
    ($packet) = array_packet(
        $version, $BINARY . varint( length $other ) . $other,
        map { $COPY . varint($_) } ($ofs) x 2
    );
    is_deeply(
        $dec->decode($packet), [ ($other) x 3 ],
        "v$version: a reused decoder does not keep strings from the last document"
    );
}

done_testing;
