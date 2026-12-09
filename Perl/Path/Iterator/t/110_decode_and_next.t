#!perl
use strict;
use warnings;

use Test::More;
use Test::Exception;
use Sereal::Path::Iterator;
use Sereal::Encoder qw/encode_sereal/;

subtest "descode simple item", sub {
    my $spi = Sereal::Path::Iterator->new( encode_sereal(100) );
    is( $spi->decode_and_next(), 100, 'decode 100' );
    is( $spi->eof(),             1,   "at EOF" );
};

subtest "descode simple array", sub {
    my $spi = Sereal::Path::Iterator->new( encode_sereal( [ 1, 2, 3 ] ) );
    $spi->step_in();
    is( $spi->decode_and_next(), 1, 'decode 1' );
    is( $spi->decode_and_next(), 2, 'decode 2' );
    is( $spi->decode_and_next(), 3, 'decode 3' );
};

subtest "descode nested array", sub {
    my $spi = Sereal::Path::Iterator->new( encode_sereal( [ 0, [ 1, 2, 3 ], 4 ] ) );

    $spi->step_in();
    $spi->next();
    $spi->step_in();

    is( $spi->decode_and_next(), 1, 'decode 1' );
    is( $spi->decode_and_next(), 2, 'decode 2' );
    is( $spi->decode_and_next(), 3, 'decode 3' );
    dies_ok( sub { $spi->decode_and_next() }, 'expect next decode_and_next() to die' );

    $spi->step_out();
    is( $spi->decode_and_next(), 4, 'decode 4' );
};

subtest "descode simple hash", sub {
    my $spi = Sereal::Path::Iterator->new( encode_sereal( { foo => 'bar' } ) );
    $spi->step_in();
    is( $spi->decode_and_next(), 'foo', 'decode foo' );
    is( $spi->decode_and_next(), 'bar', 'decode bar' );
};

subtest "decode array with an alias", sub {

    # REFN ARRAY [ "aaaa" (tracked), ALIAS to it, "zzzz" ]: decode_and_next()
    # used to resume after the alias target instead of after the ALIAS
    my $spi =
        Sereal::Path::Iterator->new( pack( "H*", "3df3726c0600282b03e4616161612e04647a7a7a7a" ) );
    $spi->step_in();
    is( $spi->decode_and_next(), 'aaaa', 'decode aaaa' );
    is( $spi->decode_and_next(), 'aaaa', 'decode the alias of aaaa' );
    is( $spi->decode_and_next(), 'zzzz', 'decode zzzz' );
};

subtest "padding before an alias" => sub {
    my $packet = encode_sereal(
        [ 'repeated string', 'repeated string' ], {
            dedupe_strings => 1, aliased_dedupe_strings => 1, protocol_version => 6,
        } );
    my $alias = rindex( $packet, chr(0x2e) );
    ok( $alias >= 0, 'encoder emitted ALIAS' ) or return;
    substr( $packet, $alias, 0 ) = chr(0x3f);
    my $it = Sereal::Path::Iterator->new($packet);
    $it->step_in;
    $it->next;
    is( $it->decode,          'repeated string', 'decode padded alias' );
    is( $it->decode_and_next, 'repeated string', 'advance past padded alias' );
    ok( $it->eof, 'ends after final alias' );
    $it->reset;
    $it->step_in(3);
    ok( $it->eof, 'step over a final scalar alias' );
};

done_testing();
