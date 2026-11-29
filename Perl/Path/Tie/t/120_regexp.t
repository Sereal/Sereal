use 5.014;
use strict;
use warnings;

use Test::More;
use Scalar::Util    qw(reftype);
use re              qw(regexp_pattern);
use Sereal::Decoder qw(decode_sereal);
use Sereal::Encoder qw(encode_sereal);
use Sereal::Path::Iterator;
use Sereal::Path::Tie;

# Fixed packets include bare REGEXP values, unlike ordinary qr// references.
# COPY and ALIAS may expose the bare referent of a previously encoded qr//.
my @cases = (
    [ 'v3 regression',        '3df3726c030042316361626361692831636162636169', sub { $_[0][0] } ],
    [ 'v6 regression',        '3df3726c060042316361626361692831636162636169', sub { $_[0][0] } ],
    [ 'array',                '3df3726c06004131636162636169',                 sub { $_[0][0] } ],
    [ 'hash',                 '3df3726c060051616b31636162636169',             sub { $_[0]{k} } ],
    [ 'nested array',         '3df3726c0600414131636162636169',               sub { $_[0][0][0] } ],
    [ 'reference to array',   '3df3726c0600284131636162636169',         sub { ${ $_[0] }->[0] } ],
    [ 'COPY referent',        '3df3726c06004228316361626361692f03',     sub { $_[0][1] } ],
    [ 'ALIAS referent',       '3df3726c06004228b16361626361692e03',     sub { $_[0][1] } ],
    [ 'COPY padded referent', '3df3726c060042283f3f316361626361692f03', sub { $_[0][1] } ],
    [ 'ALIAS copied referent', '3df3726c060043283163616263616928af032e0b', sub { $_[0][2] } ],
);

for my $case (@cases) {
    my ( $label, $hex, $fetch ) = @$case;
    subtest $label => sub {
        my $packet   = pack 'H*', $hex;
        my $expected = decode_sereal($packet);
        my $iterator = Sereal::Path::Iterator->new($packet);
        for my $attempt ( 1, 2 ) {
            my $view = Sereal::Path::Tie->new($iterator);
            my $got  = $fetch->($view);
            my $want = $fetch->($expected);
            is( reftype( \$got ), 'REGEXP',          "bare compiled type, attempt $attempt" );
            is( reftype( \$got ), reftype( \$want ), 'reference depth matches Decoder' );
            is_deeply(
                [ regexp_pattern( \$got ) ], [ regexp_pattern( \$want ) ],
                'pattern and modifiers match'
            );
            ok( 'ABC' =~ $got, 'case-insensitive match remains usable' );
            ok( 'xyz' !~ $got, 'nonmatching value stays rejected' );
        }
    };
}

subtest 'long padded referents' => sub {
    my $regexp   = pack 'H*', '31636162636169';
    my $padding  = "\x3f" x 100_000;
    my $ordinary = pack( 'H*', '3df3726c06004128' ) . $padding . $regexp;
    my $lazy     = Sereal::Path::Tie->new( Sereal::Path::Iterator->new($ordinary) );
    ok( tied(@$lazy),        'padded qr// stays lazy' );
    ok( 'ABC' =~ $lazy->[0], 'padded qr// stays usable' );

    my $copied = pack( 'H*', '3df3726c06004228' ) . $padding . $regexp . "\x2f\x03";
    my $view   = Sereal::Path::Tie->new( Sereal::Path::Iterator->new($copied) );
    my $got    = $view->[1];
    is( reftype( \$got ), 'REGEXP', 'COPY to a long padding prefix retains compiled type' );
    ok( 'ABC' =~ $got, 'copied regexp retains its modifier' );
};

subtest 'ordinary regexp references stay lazy' => sub {
    for my $data ( [qr/abc/i], { k => qr/abc/i } ) {
        my $view = Sereal::Path::Tie->new( Sereal::Path::Iterator->new( encode_sereal($data) ) );
        my $got;
        if ( ref($data) eq 'ARRAY' ) {
            ok( tied(@$view), 'array remains tied' );
            $got = $view->[0];
        }
        else {
            ok( tied(%$view), 'hash remains tied' );
            $got = $view->{k};
        }
        is( reftype($got), 'REGEXP', 'qr// retains its reference' );
        my $want = ref($data) eq 'ARRAY' ? $data->[0] : $data->{k};
        is_deeply(
            [ regexp_pattern($got) ], [ regexp_pattern($want) ],
            'qr// pattern and modifier retained'
        );
    }
};

subtest 'replacement documents have independent compatibility decisions' => sub {
    my $iterator = Sereal::Path::Iterator->new( encode_sereal( [qr/abc/i] ) );
    my $old      = Sereal::Path::Tie->new($iterator);
    ok( tied(@$old), 'ordinary document starts lazy' );
    $iterator->set( pack 'H*', '3df3726c06004131636162636169' );
    my $current = Sereal::Path::Tie->new($iterator);
    my $bare    = $current->[0];
    is( reftype( \$bare ), 'REGEXP', 'replacement retains bare compiled type' );
    ok( 'ABC' =~ $old->[0], 'old view retains its original snapshot' );
    $iterator->set( encode_sereal( [qr/xyz/i] ) );
    my $next = Sereal::Path::Tie->new($iterator);
    ok( tied(@$next),        'later ordinary document is still lazy' );
    ok( 'XYZ' =~ $next->[0], 'later document has its own regexp' );
};

done_testing();
