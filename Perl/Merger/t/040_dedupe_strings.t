#!perl
use strict;
use warnings;
use Test::More;

use Sereal::Merger  qw(:all);
use Sereal::Encoder qw(encode_sereal);
use Sereal::Decoder qw(decode_sereal);

# strings of every length up to 40 at varying offsets, so that the string
# table hashes unaligned data of every size
my @docs = map {
    encode_sereal( [
            "x" x ( $_ % 7 ), "a fairly long string " . ( "y" x $_ ),
            bless( { k => 1 }, "Some::Class" ) ] )
} 0 .. 40;
my $expected = [ map { decode_sereal($_) } @docs, @docs ];

my $plain = Sereal::Merger->new();
$plain->append_all( [ @docs, @docs ] );
my $plain_out = $plain->finish();

my $deduped = Sereal::Merger->new( { dedupe_strings => 1 } );
$deduped->append_all( [ @docs, @docs ] );
my $deduped_out = $deduped->finish();

is_deeply( decode_sereal($deduped_out), $expected, "deduplicated output decodes" );
cmp_ok( length $deduped_out, '<', length $plain_out, "and is smaller" );

for my $length ( 11, 40 ) {
    my $s   = "a" x $length;
    my $doc = encode_sereal( [ $s, \$s, \$s ] );
    my $m   = Sereal::Merger->new( { dedupe_strings => 1 } );
    $m->append_all( [ $doc, $doc ] );
    my ( $first, $second ) = @{ decode_sereal( $m->finish ) };
    is( $second->[1], $second->[2], "refs within one packet share a $length-byte scalar" );
    isnt( $first->[1], $second->[1], "refs in different packets stay distinct" );
    ${ $second->[2] } = 'changed';
    is( ${ $second->[1] }, 'changed', "mutation reaches the other ref in the same packet" );
    is( ${ $first->[1] },  $s,        "mutation leaves the other packet intact" );
}

done_testing;
