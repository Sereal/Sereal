#!perl
use strict;
use warnings;
use Test::More;

use Sereal::Merger  qw(:all);
use Sereal::Encoder qw(encode_sereal);
use Sereal::Decoder qw(decode_sereal);

my @docs     = map { encode_sereal( { id => $_, text => "compressible " x 20 } ) } 1 .. 5;
my $expected = [ map { decode_sereal($_) } @docs ];

sub encoding_of { my ($doc) = @_; return ord( substr( $doc, 4, 1 ) ) >> 4 }

for my $case ( [ SRL_SNAPPY, 'Snappy', 2 ], [ SRL_ZLIB, 'Zlib', 3 ], [ SRL_ZSTD, 'Zstd', 4 ] ) {
    my ( $compress, $name, $encoding ) = @$case;
    my $mrg = Sereal::Merger->new( { compress => $compress } );
    $mrg->append_all( \@docs );
    my $out = $mrg->finish();
    is( encoding_of($out), $encoding, "$name: output is marked as compressed" );
    is_deeply( decode_sereal($out), $expected, "$name: output decodes" );

    $mrg = Sereal::Merger->new( { compress => $compress, compress_level => 1 } );
    $mrg->append_all( \@docs );
    is_deeply(
        decode_sereal( $mrg->finish() ), $expected,
        "$name: output with compress_level decodes"
    );
}

{
    my $mrg = Sereal::Merger->new( { compress => SRL_ZSTD } );
    $mrg->append_all( \@docs );
    my $out = $mrg->finish( encode_sereal( { header => 1 }, { protocol_version => 6 } ) );
    is_deeply(
        Sereal::Decoder::decode_sereal_with_header_data($out), [ { header => 1 }, $expected ],
        "compressed output with a user header decodes"
    );
}

{
    my $enc = Sereal::Encoder->new( { protocol_version => 6 } );
    my $mrg = Sereal::Merger->new( { compress => SRL_ZSTD } );
    $mrg->append_all( \@docs );
    my $metadata = { source => [ 1, 2 ] };
    my $header   = $enc->encode( $metadata, 'x' x 150 );
    my $out      = $mrg->finish($header);
    is_deeply(
        Sereal::Decoder::decode_sereal_with_header_data($out), [ $metadata, $expected ],
        "user header uses the body of a packet with a multi-byte header length"
    );
    is( $mrg->finish($header), $out, "finishing again preserves the compressed output" );
}

is( SRL_UNCOMPRESSED, 0, "SRL_UNCOMPRESSED is exported" );

ok(
    !eval { Sereal::Merger->new( { compress => SRL_ZSTD, protocol_version => 3 } ); 1 },
    "zstd needs protocol version 4"
);
like( $@, qr/requires protocol version 4/, "with an error saying so" );

ok( !eval { Sereal::Merger->new( { compress => 42 } ); 1 }, "unknown compression is rejected" );

{

    package Local::Packet;
    use overload '""' => sub { $_[0][0] };

    package Local::PacketSource;
    use Scalar::Util qw(weaken);
    sub TIEARRAY  { bless { packets => $_[1], retained => [] }, $_[0] }
    sub FETCHSIZE { scalar @{ $_[0]{packets} } }

    sub FETCH {
        my ( $self, $index ) = @_;
        push @{ $self->{retained} }, defined( $self->{previous} ) ? 1 : 0;
        my $packet = bless [ $self->{packets}[$index] ], 'Local::Packet';
        $self->{previous} = $packet;
        weaken( $self->{previous} );
        return $packet;
    }
}

{
    my $value  = 'repeat' x 1000;
    my $packet = encode_sereal( $value, { compress => SRL_ZSTD } );
    my @batch;
    my $source = tie @batch, 'Local::PacketSource', [ $packet, $packet, $packet, 'invalid' ];
    my $mrg    = Sereal::Merger->new( { dedupe_strings => 1 } );
    ok( !eval { $mrg->append_all( \@batch ); 1 }, 'a bad packet stops the compressed batch' );
    like( $@, qr/Bad Sereal header/, 'append_all propagates the packet error' );
    is_deeply(
        $source->{retained}, [ 0, 0, 0, 0 ],
        'append_all releases per-document temporaries before fetching the next packet'
    );
    is( $mrg->elements_merged, 3, 'completed documents survive the error' );
    $mrg->append($packet);
    is_deeply(
        decode_sereal( $mrg->finish ), [ ($value) x 4 ],
        'can continue after the failed batch'
    );
}

done_testing;
