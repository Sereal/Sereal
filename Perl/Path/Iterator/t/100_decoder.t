#!perl
use strict;
use warnings;

use Test::More;
use Test::Exception;
use Scalar::Util qw(blessed isweak refaddr weaken);
use Sereal::Path::Iterator;
use Sereal::Encoder qw/encode_sereal/;

subtest "descode simple item", sub {
    my $spi = Sereal::Path::Iterator->new( encode_sereal(100) );
    is( $spi->decode(), 100, 'decode 100' );
};

subtest "decode REFP", sub {
    my $a   = [ 1, 2, 3 ];
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ $a, $a ],
        ) );

    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), $a, 'decode array' );
};

subtest "decode REFP to hash", sub {
    my $h   = { a => 1, b => [ 2, 3 ] };
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ $h, $h ],
        ) );

    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), $h, 'decode hash' );
};

subtest "decode nested REFP", sub {
    my $a   = [ 1, 2, 3 ];
    my $b   = [ 4, 5, 6, $a ];
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ $a, $b ],
        ) );

    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), $b, 'decode array' );
};

subtest "decode COPY", sub {
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ 'long_test_string', 'long_test_string' ],
            { dedupe_strings => 1 },
        ) );

    $spi->step_in(2);
    is( $spi->decode(), 'long_test_string', 'decode string' );
};

subtest "decode OBJECTV", sub {
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ ( bless { a => 1 }, "Foo" ), ( bless { b => 1 }, "Foo" ) ],
        ) );

    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), { b => 1 }, 'decode blessed' );
    is( blessed( $spi->decode ), 'Foo', 'OBJECTV outside original class definition is blessed' );
};

subtest "double decode of OBJECTV", sub {
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ ( bless {}, "Foo" ), ( bless {}, "Foo" ) ],
        ) );

    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), {}, 'decode blessed' );
    is_deeply( $spi->decode(), {}, 'decode blessed' );
};

subtest "decode ALIAS", sub {
    my $spi = Sereal::Path::Iterator->new(
        encode_sereal(
            [ 'long_test_string', 'long_test_string', ['long_test_string'] ],
            { dedupe_strings => 1, aliased_dedupe_strings => 1 },
        ) );

    $spi->step_in(2);
    is( $spi->decode(), 'long_test_string', 'decode aliased string directly' );
    $spi->next();
    is_deeply( $spi->decode(), ['long_test_string'], 'decode aliased indirectly' );
};

subtest "finalize each partial decode" => sub {
    my $obj  = bless ['value'], 'Iterator::TestObject';
    my $pair = [ $obj, $obj ];
    weaken( $pair->[1] );
    my $it = Sereal::Path::Iterator->new( encode_sereal( [ $pair, $obj ] ) );
    $it->step_in;
    for ( 1 .. 2 ) {
        my $decoded = $it->decode;
        is( blessed( $decoded->[0] ), ref($obj), 'ordinary object retains its class' );
        ok( isweak( $decoded->[1] ), 'second link remains weak within the result' );
        is( refaddr( $decoded->[0] ), refaddr( $decoded->[1] ), 'shared referent retained' );
    }
    $it->next;
    is( blessed( $it->decode ), ref($obj), 'independent lookup of prior object retains its class' );

    my $packet = encode_sereal( [ $obj, 'missing bytes' ] );
    chop $packet;
    $it->set($packet);
    ok( !eval { $it->decode; 1 }, 'incomplete aggregate fails after reading an object' );
    $it->step_in;
    is( blessed( $it->decode ), ref($obj), 'failed aggregate leaves no pending blessing' );
};

subtest "keep frozen arguments without invoking THAW" => sub {
    {

        package Iterator::TestFrozen;
        sub FREEZE { return 42 }
        sub THAW   { die 'unexpected THAW' }
    }
    my $packet =
        encode_sereal( [ bless( {}, 'Iterator::TestFrozen' ) ], { freeze_callbacks => 1 } );
    my $it = Sereal::Path::Iterator->new($packet);
    $it->step_in;
    for ( 1 .. 2 ) {
        my $value = $it->decode;
        is( blessed($value), 'Sereal::Decoder::THAW_args', 'frozen wrapper preserved' );
        is_deeply(
            [@$value], [ 42, 'Iterator::TestFrozen' ],
            'wrapper contains arguments and class'
        );
    }
    $it->set(
        encode_sereal(
            [ map { bless {}, 'Iterator::TestFrozen' } 1 .. 2 ], { freeze_callbacks => 1 } ) );
    $it->step_in;
    $it->next;
    is( blessed( $it->decode ), 'Sereal::Decoder::THAW_args', 'OBJECTV_FREEZE also finalizes' );
};

subtest "track class definitions outside the selected value" => sub {
    my $header = "=\xF3rl\x06\x00";
    my @bodies = (

        # [[1], bless(the earlier array, Foo), the earlier array]
        '4328ab01012c63466f6f29032903',

        # [bless(REFN PAD tracked ARRAY [1], Foo), REFP]
        '422c63466f6f283fab01012909',

        # [bless(tracked ARRAYREF_1 [1], Foo), REFP or ALIAS]
        '422c63466f6fc1012907', '422c63466f6fc1012e07',
    );
    my $encoder = Sereal::Encoder->new( { canonical => 1 } );
    my $it      = Sereal::Path::Iterator->new;
    for my $body (@bodies) {
        $it->set( $header . pack( 'H*', $body ) );
        my $whole = $it->decode;
        $it->step_in;
        for my $index ( reverse 0 .. $#$whole ) {
            $it->array_goto($index);
            is(
                $encoder->encode( $it->decode ), $encoder->encode( $whole->[$index] ),
                "partial value $index matches complete graph for $body"
            );
        }
    }

    my $cycle = bless [], 'Iterator::Cyclic';
    push @$cycle, $cycle;
    $it->set( encode_sereal( [ $cycle, $cycle ] ) );
    pop @$cycle;
    $it->step_in;
    $it->array_goto(1);
    my $decoded = $it->decode;
    is( blessed($decoded), 'Iterator::Cyclic',       'external REFP retains class' );
    is( refaddr($decoded), refaddr( $decoded->[0] ), 'and retains its cycle' );
    pop @$decoded;
};

subtest "external aliases and weak object references" => sub {
    my $header = "=\xF3rl\x06\x00";

    # [tracked 'x', [tracked ALIAS to 'x', ALIAS to the ALIAS]]
    my $it = Sereal::Path::Iterator->new( $header . pack( 'H*', '42e17842ae022e05' ) );
    $it->step_in;
    $it->next;
    $it->step_in;
    $it->next;
    is( $it->decode_and_next, 'x', 'an isolated alias can refer to another alias' );

    # [OBJECT Foo WEAKEN REFN tracked ARRAY [1], REFP to the array]
    $it->set( $header . pack( 'H*', '422c63466f6f3028ab01012909' ) );
    $it->step_in;
    my @info = $it->info;
    is( $info[2], 'Foo', 'info recognizes the weak object wrapper' );
    $it->step_in;
    is( $it->decode, 1, 'step inside a weak object' );
    $it->step_out;
    is( blessed( $it->decode ), 'Foo', 'strong REFP to the weak object retains its class' );
};

done_testing();
