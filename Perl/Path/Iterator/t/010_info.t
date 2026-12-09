#!perl
use strict;
use warnings;

use Test::More;
use Data::Dumper;
use Sereal::Path::Iterator;
use Sereal::Encoder qw/encode_sereal/;

my $spi;

$spi = Sereal::Path::Iterator->new( encode_sereal(1) );
is_deeply( [ $spi->info() ], [ SRL_INFO_SCALAR, 1 ], "info of SCALAR" );

$spi = Sereal::Path::Iterator->new( encode_sereal( [ 1, 2, 3 ] ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_ARRAY, 3 ], "info of ARRAYREF_3" );

$spi = Sereal::Path::Iterator->new( encode_sereal( { foo => 'bar', foofoo => 'barbar' } ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_HASH, 2 ], "info of HASHREF_2" );

$spi = Sereal::Path::Iterator->new( encode_sereal( \{} ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_REF, 1 ], "info of REFN HASHREF_0" );

$spi = Sereal::Path::Iterator->new( encode_sereal( \[] ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_REF, 1 ], "info of REFN ARRAYREF_0" );

$spi = Sereal::Path::Iterator->new( encode_sereal( \"scalar" ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_SCALAR, 1 ], "info of REFN SCALAR" );

$spi = Sereal::Path::Iterator->new( encode_sereal( \\"scalar" ) );
is_deeply( [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_REF, 1 ], "info of REFN REFN SCALAR" );

$spi = Sereal::Path::Iterator->new( encode_sereal( bless {}, "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_HASH, 0, 'Foo' ],
    "info of OBJECT REFN HASHREF_0"
);

$spi = Sereal::Path::Iterator->new(
    encode_sereal( bless { foo => 'bar', foofoo => 'barbar' }, "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_HASH, 2, 'Foo' ],
    "info of OBJECT REFN HASHREF_2"
);

$spi = Sereal::Path::Iterator->new( encode_sereal( bless [], "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_ARRAY, 0, 'Foo' ],
    "info of OBJECT REFN ARRAYREF_0"
);

$spi = Sereal::Path::Iterator->new(
    encode_sereal( bless [ foo => 'bar', foofoo => 'barbar' ], "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_ARRAY, 4, 'Foo' ],
    "info of OBJECT REFN ARRAYREF_4"
);

my $s = "scalar";
$spi = Sereal::Path::Iterator->new( encode_sereal( bless \$s, "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_SCALAR, 1, 'Foo' ],
    "info of OBJECT REFN SCALAR"
);

my $s1 = "scalar";
$spi = Sereal::Path::Iterator->new( encode_sereal( bless \\$s1, "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_REF, 1, 'Foo' ],
    "info of OBJECT REFN REFN SCALAR"
);

$spi = Sereal::Path::Iterator->new( encode_sereal( bless \( bless {}, "Foo" ), "Foo" ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_BLESSED | SRL_INFO_REF_TO | SRL_INFO_REF, 1, 'Foo' ],
    "info of OBJECT REFN REFN SCALAR"
);

$spi = Sereal::Path::Iterator->new( encode_sereal( \( bless {}, "Foo" ) ) );
is_deeply(
    [ $spi->info() ], [ SRL_INFO_REF_TO | SRL_INFO_REF, 1 ],
    "info of OBJECT REFN REFN SCALAR"
);

subtest "Unicode class names" => sub {
    my $class = "Test::Unicode" . chr(0x100);
    my $bytes = $class;
    utf8::encode($bytes);

    # Both packets contain OBJECT followed by OBJECTV with the same class.
    # The modern Encoder writes STR_UTF8. Before Perl 5.16 the Encoder
    # gets only the stash's name bytes and writes a binary string.
    my $utf8_packet =
        pack( 'H*', '3df3726c0700422c270f546573743a3a556e69636f6465c480282b002d03282b00' );
    my $byte_packet =
        pack( 'H*', '3df3726c0700422c6f546573743a3a556e69636f6465c480282b002d03282b00' );
    my $native_packet = encode_sereal( [ bless( {}, $class ), bless( {}, $class ) ] );
    for my $case (
        [ 'STR_UTF8',     $utf8_packet,   $class ], [ 'SHORT_BINARY', $byte_packet, $bytes ],
        [ 'live Encoder', $native_packet, $] < 5.016 ? $bytes : $class ] )
    {
        my ( $label, $packet, $expected ) = @$case;
        my $it = Sereal::Path::Iterator->new($packet);
        $it->step_in;
        for my $tag (qw(OBJECT OBJECTV)) {
            my ( undef, undef, $name ) = $it->info;
            is( $name, $expected, "$label $tag class name" );
            is(
                !!utf8::is_utf8($name), !!utf8::is_utf8($expected),
                "$label $tag class name UTF8 flag"
            );
            $it->next;
        }
    }
};

done_testing();
