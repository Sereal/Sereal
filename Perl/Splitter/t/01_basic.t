#!perl
use strict;
use warnings;
use Test::More;
use Scalar::Util qw(blessed isweak refaddr weaken);

use Sereal::Splitter qw(SRL_ZLIB);

use Sereal::Encoder qw(encode_sereal);
use Sereal::Decoder qw(decode_sereal);

# split, decode every chunk and check that the chunks add up to the input
sub check_split {
    my ( $name, $data, $encoder_opt, %splitter_opt ) = @_;
    my $o =
        Sereal::Splitter->new( { input => encode_sereal( $data, $encoder_opt ), %splitter_opt } );
    my @elements;
    while ( defined( my $chunk = $o->next_chunk() ) ) {
        push @elements, @{ decode_sereal($chunk) };
    }
    is_deeply( \@elements, $data, $name );
}

check_split(
    "no refp / copy tag",
    [ { foo => 1 }, { bar => 2 } ], {}, chunk_size => 1
);

check_split(
    "with a copy tag inside the chunk",
    [ { foobarbaz => 1 }, { foobarbaz => 2 } ], { dedupe_strings => 1 }, chunk_size => 200
);

check_split(
    "with a copy tag pointing to outside of the chunk",
    [ { foobarbaz => 1 }, { foobarbaz => 2 } ], { dedupe_strings => 1 }, chunk_size => 1
);

check_split(
    "with an objectv",
    [ bless( { aaa => 1 }, 'My::Foo' ), bless( { bbb => 1 }, 'My::Foo' ) ],
    { dedupe_strings => 1 }, chunk_size => 200
);

check_split(
    "with an objectv pointing to outside of the chunk",
    [ bless( { aaa => 1 }, 'My::Foo' ), bless( { bbb => 1 }, 'My::Foo' ) ],
    { dedupe_strings => 1 }, chunk_size => 1
);

{
    my $t = { foo => 1 };
    check_split(
        "with a refp", [ $t, $t ], { dedupe_strings => 1 }, chunk_size => 200,
        compress => SRL_ZLIB
    );

    my $o = Sereal::Splitter->new( { input => encode_sereal( [ $t, $t ] ), chunk_size => 200 } );
    my $struct = decode_sereal( $o->next_chunk() );
    is( $struct->[0], $struct->[1], "a refp inside the chunk is kept as a reference" );

    check_split( "with a refp pointing to outside of the chunk", [ $t, $t ], {}, chunk_size => 1 );
}

{
    my $s = "aliased string value";
    check_split(
        "with aliases",                                       [ $s, $s, [$s] ],
        { dedupe_strings => 1, aliased_dedupe_strings => 1 }, chunk_size => 1
    );
}

check_split(
    "regexps with the same modifiers in one chunk",
    [ qr/foo/i, qr/bar/i ], {}, chunk_size => 200
);

{
    my $one    = bless [1], 'SplitterTest';
    my $two    = bless [2], 'SplitterTest';
    my $regexp = qr/word/i;
    check_split(
        "cross-chunk REFP preserves OBJECT, OBJECTV and regexp classes",
        [ $one, $two, $one, $two, $regexp, $regexp ], {}, chunk_size => 1
    );

    my $pair = [];
    $pair->[0] = bless \$pair->[1], 'SplitterLeft';
    $pair->[1] = bless \$pair->[0], 'SplitterRight';
    my $splitter = Sereal::Splitter->new( { input => encode_sereal($pair), chunk_size => 1 } );
    my $chunk    = decode_sereal( $splitter->next_chunk() );
    for my $index ( 0, 1 ) {
        my $slot = \$chunk->[$index];
        my $step = $$slot;
        is( blessed($slot), blessed( \$pair->[$index] ), 'chunk slot retains its class' );
        is(
            refaddr($$step), refaddr($slot),
            'chunk slot participates in the original two-node cycle'
        );
    }
    undef $chunk->[0];
    undef $pair->[0];
}

{

    package SplitterFrozen;
    sub FREEZE { return $_[0]->{value} }
    sub THAW   { my ( $class, $serializer, $value ) = @_; return bless { value => $value }, $class }
}
{
    my $a = bless { value => 1 }, 'SplitterFrozen';
    my $b = bless { value => 2 }, 'SplitterFrozen';
    check_split(
        "cross-chunk references preserve FREEZE and OBJECTV_FREEZE",
        [ $a, $b, $b, $a ], { freeze_callbacks => 1 }, chunk_size => 1
    );
}

{
    my @values = (42);
    $values[1] = bless \$values[0], 'SplitterSlot';
    my $packet = encode_sereal( \@values );
    my $large  = Sereal::Splitter->new( { input => $packet, chunk_size => 1000 } );
    my $both   = decode_sereal( $large->next_chunk() );
    is( blessed( \$both->[0] ), 'SplitterSlot', 'a shared slot in one chunk keeps its blessing' );
    is( refaddr( \$both->[0] ), refaddr( $both->[1] ), 'the object refers to that very slot' );

    my $small = Sereal::Splitter->new( { input => $packet, chunk_size => 1 } );
    my $whole = decode_sereal( $small->next_chunk() );
    is( $whole->[0],             42,             'a small size target preserves the scalar' );
    is( blessed( \$whole->[0] ), 'SplitterSlot', 'retain the slot through the later blessing' );
    is(
        refaddr( $whole->[1] ), refaddr( \$whole->[0] ),
        'the reference and the slot remain together'
    );
    ok( !defined $small->next_chunk(), 'one chunk spans the later OBJECT' );
}

{
    my $root = ['value'];
    push @$root, $root;
    my $splitter = Sereal::Splitter->new( { input => encode_sereal($root), chunk_size => 1 } );
    my $chunk    = decode_sereal( $splitter->next_chunk() );
    is(
        refaddr( $chunk->[1] ), refaddr($chunk),
        'a link to the input root targets the output root'
    );
    ok( !defined $splitter->next_chunk(), 'the self-referential array stays in one chunk' );
    pop @$root;
    pop @$chunk;
}

{
    # OBJECT Foo with a tracked compact arrayref. The reference slot and
    # its referent are distinct targets when another chunk replays it.
    my $header = "=\xf3rl\x06\x00";
    for my $backref ( "\x29", "\x2e" ) {
        my $doc      = $header . "\x42\x2c\x63Foo\xc1\x01" . $backref . "\x07";
        my $expected = decode_sereal($doc);
        my $splitter = Sereal::Splitter->new( { input => $doc, chunk_size => 1 } );
        my @values;
        while ( defined( my $part = $splitter->next_chunk() ) ) {
            push @values, @{ decode_sereal($part) };
        }
        is_deeply(
            \@values, $expected,
            'preserve class and reference depth for tracked compact reference'
        );
    }
}

{
    my $doc      = "=\xf3rl\x06\x00\x43\x28\xab\x01\x01\x2c\x63Foo\x29\x03\x29\x03";
    my $splitter = Sereal::Splitter->new( { input => $doc, chunk_size => 1 } );
    my $first    = decode_sereal( $splitter->next_chunk() );
    my $last     = decode_sereal( $splitter->next_chunk() );
    is( blessed( $first->[0] ), 'Foo', 'the earlier aggregate receives its later blessing' );
    is(
        refaddr( $first->[0] ), refaddr( $first->[1] ),
        'coalescing preserves the blessed referent'
    );
    is( blessed( $last->[0] ), 'Foo', 'a later independent reference keeps its class' );
    ok( !defined $splitter->next_chunk(), 'only the necessary span exceeds the size target' );
}

{
    for my $weak_index ( 0, 1 ) {
        my $obj    = bless [1], 'SplitterWeak';
        my $values = [ $obj, $obj ];
        weaken( $values->[$weak_index] );
        my $s     = Sereal::Splitter->new( { input => encode_sereal($values), chunk_size => 1 } );
        my $chunk = decode_sereal( $s->next_chunk() );
        is( blessed( $chunk->[$weak_index] ), 'SplitterWeak', 'weak object keeps its class' );
        ok( isweak( $chunk->[$weak_index] ), 'weak link stays weak' );
        is(
            refaddr( $chunk->[0] ), refaddr( $chunk->[1] ),
            'strong owner stays in the weak link chunk'
        );
    }
    my $doc   = "=\xf3rl\x06\x00\x42\x2c\x63Foo\x30\x28\xab\x01\x01\x29\x09";
    my $s     = Sereal::Splitter->new( { input => $doc, chunk_size => 1 } );
    my $chunk = decode_sereal( $s->next_chunk() );
    ok( isweak( $chunk->[0] ), 'OBJECT can contain WEAKEN before REFN' );
    is( blessed( $chunk->[1] ), 'Foo', 'strong reference to that referent keeps its blessing' );
}

SKIP: {
    skip 'Perl threads unavailable', 2 unless eval { require threads; 1 };
    my $splitter    = Sereal::Splitter->new( { input => encode_sereal( [1] ), chunk_size => 1 } );
    my $child_class = threads->create( sub { ref($splitter) } )->join();
    isnt( $child_class, 'Sereal::Splitter', 'child does not inherit the native splitter' );
    is_deeply(
        decode_sereal( $splitter->next_chunk() ), [1],
        'parent splitter survives thread exit'
    );
}

done_testing;
