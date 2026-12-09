#!perl
use strict;
use warnings;
use Test::More;

use Sereal::Splitter qw(create_header_data_template);
use lib 't/lib';
use Sereal::TestSet qw(short_string varint read_varint_at);

use Sereal::Encoder qw(encode_sereal);
use Sereal::Decoder qw(decode_sereal decode_sereal_with_header_data);

if (1) {

    my $data = encode_sereal( [ { foo => 1 }, { bar => 2 } ] );
    my $o    = Sereal::Splitter->new( {
        chunk_size           => 1000, input => $data,
        header_data_template => create_header_data_template( { count => '__$CNT__' } ),
    } );

    while ( defined( my $chunk = $o->next_chunk() ) ) {
        my $struct = decode_sereal($chunk);
        is_deeply( $struct, [ { foo => 1 }, { bar => 2 } ] );
        ( my $header ) = @{ decode_sereal_with_header_data($chunk) };
        is( $header->{count}, 2 );
    }

    pass;

}

# create_header_data_template({ count => '__$COUNT$__' });

pass;

{
    my $marker   = '__$CNT__';
    my $payload  = "data h${marker} suffix";
    my $data     = encode_sereal( [ 1, 2 ] );
    my $template = create_header_data_template( [ $payload, { $marker => 13 }, $marker ] );
    my $splitter = Sereal::Splitter->new( {
        input => $data, chunk_size => 100, header_data_template => $template,
    } );
    my ($header) = @{ decode_sereal_with_header_data( $splitter->next_chunk() ) };
    is_deeply(
        $header, [ $payload, { $marker => 13 }, 2 ],
        'replace only the literal count value, preserving strings and hash keys'
    );
}

{
    my $data = encode_sereal( [1] );
    my $text = 'a' x 150;              # multi-byte suffix length
    local $Sereal::Encoder::DefaultKey = '0123456789abcdef';
    my $splitter = Sereal::Splitter->new( {
        input                => $data, chunk_size => 100,
        header_data_template => create_header_data_template( [ $text, '__$CNT__' ] ),
    } );
    is_deeply(
        decode_sereal_with_header_data( $splitter->next_chunk() ), [ [ $text, 1 ], [1] ],
        'extract only the header suffix when the Encoder uses a checksum envelope'
    );
}

{
    my $body     = "\x42\x68" . '__$CNT__' . "\x51\x2f\x02\x01";
    my $template = chr( 1 + length($body) ) . "\x01" . $body;
    my $packet   = "=\xf3rl\x06" . $template . "\x41\x01";
    is_deeply(
        decode_sereal_with_header_data($packet)->[0], [ '__$CNT__', { '__$CNT__' => 1 } ],
        'source header uses a COPY of the placeholder as a hash key'
    );
    eval {
        Sereal::Splitter->new(
            { input => $packet, chunk_size => 100, header_data_template => $template } );
    };
    like(
        $@, qr/count placeholder as a string reference/,
        'reject a template that would turn a key into a COPY of an integer'
    );

    my $marker   = '__$CNT__';
    my $ordinary = Sereal::Splitter->new( {
        input                => $packet, chunk_size => 100,
        header_data_template =>
            create_header_data_template( [ $marker, { $marker => 1 }, { $marker => 2 } ] ),
    } );
    is_deeply(
        decode_sereal_with_header_data( $ordinary->next_chunk() )->[0],
        [ 1, { $marker => 1 }, { $marker => 2 } ],
        'the template helper preserves repeated keys after the marker'
    );
}

{
    # [ {count => <tracked marker>, next => 'tail'}, COPY of 'tail', REFP to marker ]
    my $body          = "\x43\x52" . short_string('count');
    my $marker_offset = length($body) + 1;
    $body .= short_string( '__$CNT__', 1 ) . short_string('next');
    my $tail_offset = length($body) + 1;
    $body .= short_string('tail') . "\x2f" . varint($tail_offset) . "\x29" . varint($marker_offset);
    my $template = varint( 1 + length($body) ) . "\x01" . $body;
    for my $count ( 1, 127, 128, 16384 ) {
        my $splitter = Sereal::Splitter->new( {
            input                => encode_sereal( [ (0) x $count ] ), chunk_size => 100_000,
            header_data_template => $template,
        } );
        my $chunk = $splitter->next_chunk();
        my ( undef, $flags_at ) = read_varint_at( $chunk, 5 );
        my $slot_at   = $flags_at + $marker_offset;
        my $wire      = varint($count);
        my $varint_at = $slot_at + 9 - length($wire);
        is(
            substr( $chunk, $slot_at, 9 ),
            "\xbf" . ( "\x3f" x ( 7 - length($wire) ) ) . "\x20" . $wire,
            "$count uses a canonical VARINT and keeps the tracked offset"
        );
        my ( $value, $next_at ) = read_varint_at( $chunk, $varint_at );
        is( $value,   $count,       "$count fits the native UV reader" );
        is( $next_at, $slot_at + 9, 'the next key stays at its original offset' );
        my ( $header, $values ) = @{ decode_sereal_with_header_data($chunk) };
        is( scalar @$values, $count, 'header count agrees with chunk size' );
        is_deeply(
            $header, [ { count => $count, next => 'tail' }, 'tail', \$count ],
            'following key, COPY target, and reference to the count decode'
        );
        $header->[0]{count} = -1;
        is( ${ $header->[2] }, -1, 'reference still targets the count slot' );
    }
}

done_testing;
