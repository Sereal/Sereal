#!perl
use strict;
use warnings;

use Sereal::Path;
use Sereal::Encoder qw/encode_sereal/;
use Test::More;
use Scalar::Util ();
use Data::Dumper;

my $sp = Sereal::Path->new( encode_sereal( ['test'] ) );
is_deeply( $sp->value('$'), ['test'], 'root query returns the whole document' );
ok( $sp->value('$[0]') eq 'test', '->value() upon match' );
ok( !defined $sp->value('$[1]'),  '->value() upon mismatch' );

ok( 1 == $sp->values('$[0]'), '->values() in scalar context upon match' );
ok( 0 == $sp->values('$[1]'), '->values() in scalar context upon mismatch' );

is_deeply( [ $sp->values('$[0]') ], ['test'], '->values() in list context upon match' );
is_deeply( [ $sp->values('$[1]') ], [],       '->values() in list context upon match' );

my $ok = eval { $sp->set( encode_sereal( ['set'] ) ); 1 };
ok( $ok, "set Sereal::Path" );

ok( $sp->value('$[0]') eq 'set', '->value() upon match after seting' );
ok( !defined $sp->value('$[1]'), '->value() upon mismatch after seting' );

subtest "set and retain iterator" => sub {
    my $it   = Sereal::Path::Iterator->new( encode_sereal( [10] ) );
    my $path = Sereal::Path->new($it);
    $it = undef;
    is( $path->value('$[0]'), 10, 'keeps iterator alive after caller releases it' );
    for my $invalid ( undef, 'bad packet' ) {
        ok( !eval { $path->set($invalid); 1 }, 'rejects invalid replacement' );
        is( $path->value('$[0]'), 10, 'original remains usable' );
    }
    $path->set( encode_sereal( [20] ) );
    is( $path->value('$[0]'), 20, 'replaces borrowed iterator with document' );
};

subtest "nested unions" => sub {
    my $path = Sereal::Path->new( encode_sereal( { a => { x => 1 }, b => { x => 2 } } ) );
    is_deeply(
        [ $path->values('$[b,missing,a,b].x') ], [ 2, 1, 2 ],
        'hash siblings in query order'
    );
    $path->set( encode_sereal( [ [ 10, 11 ], [ 20, 21 ] ] ) );
    is_deeply( [ $path->values('$[1,0,1][0]') ], [ 20, 10, 20 ], 'array siblings in query order' );
};

subtest "character and octet hash keys" => sub {
    my $char  = chr(0x100);
    my $bytes = pack( 'C*', 0xc4, 0x80 );
    my $path  = Sereal::Path->new( encode_sereal( { $char => 1, $bytes => 2 } ) );
    is( $path->value( '$.' . $bytes ), 2, 'binary key' );
    is( $path->value( '$.' . $char ),  1, 'Unicode key' );
};

subtest "Path objects stay in their creating interpreter" => sub {
    plan skip_all => 'requires ithreads' unless eval { require threads; 1 };
    my $path  = Sereal::Path->new( encode_sereal( [42] ) );
    my $child = threads->create( sub { return Scalar::Util::blessed($path) || '' } );
    is( $child->join,         '', 'child received no live Path object' );
    is( $path->value('$[0]'), 42, 'parent Path survives child shutdown' );
};

subtest "bounded array indices and slices" => sub {
    my $path = Sereal::Path->new( encode_sereal( [ 10, 12 ] ) );
    is_deeply( [ $path->values('$[4294967296]') ],  [], 'large positive index misses' );
    is_deeply( [ $path->values('$[-4294967296]') ], [], 'large negative index misses' );
    is_deeply(
        [ $path->values('$[0,nope,1x,1]') ], [ 10, 12 ],
        'only complete numeric tokens match'
    );
    is_deeply(
        [ $path->values('$[-999999999999999999999:999999999999999999999]') ],
        [ 10, 12 ], 'oversized slice bounds clip to the array'
    );
    is_deeply( [ $path->values('$[::4294967296]') ], [10], 'oversized stride runs once' );
};

ok( Sereal::Path->CLONE_SKIP, 'Path opts out of ithread cloning' );

subtest "query depth limits" => sub {
    my $cycle = { name => 'ok' };
    $cycle->{self} = $cycle;
    my $packet = encode_sereal($cycle);
    delete $cycle->{self};
    my $path = Sereal::Path->new( $packet, { max_query_depth => 3 } );
    is( $path->value('$.self.self.name'), 'ok', 'exact limit accepted' );
    ok( !eval { $path->value('$.self.self.self.name'); 1 }, 'longer path rejected' );
    like( $@, qr/max_query_depth \(3\)/, 'error identifies configured limit' );
    is( $path->value('$.name'), 'ok', 'a shorter query still works' );
    $path = Sereal::Path->new($packet);
    is( $path->value( '$' . ( '.self' x 255 ) . '.name' ), 'ok', 'default depth boundary works' );
    ok( !eval { $path->value( '$' . '.self' x 256 . '.name' ); 1 }, 'default limit enforced' );
    like( $@, qr/max_query_depth \(256\)/, 'default limit reported' );

    for my $bad ( 0, -1, 1.5, 'none' ) {
        ok(
            !eval { Sereal::Path->new( $packet, { max_query_depth => $bad } ); 1 },
            'invalid limit rejected'
        );
    }
};

done_testing();
