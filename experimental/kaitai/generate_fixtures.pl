#!/usr/bin/env perl
use v5.36;
use FindBin qw($RealBin);
use File::Spec;
use File::Path qw(make_path);
use JSON::PP;
use lib map { File::Spec->catdir( $RealBin, '..', '..', 'Perl', $_ ) } 'Encoder/blib/lib',
    'Encoder/blib/arch', 'Decoder/blib/lib',
    'Decoder/blib/arch', 'shared/t/lib';
use Sereal::Encoder qw(SRL_SNAPPY SRL_ZLIB SRL_ZSTD);
use Sereal::Decoder;
use Sereal::TestSet::Corpus qw(packet_names read_packet);

my $output = shift // die "Usage: $0 OUTPUT_DIRECTORY\n";
die "Unexpected arguments\n" if @ARGV;
make_path($output);
my @manifest;

sub save_packet ( $name, $bytes, $source = 'generated' ) {
    my $file = sprintf '%04d.srl', scalar @manifest;
    open my $fh, '>:raw', File::Spec->catfile( $output, $file ) or die "$file: $!";
    print {$fh} $bytes or die "$file: $!";
    close $fh          or die "$file: $!";
    push @manifest, { file => $file, name => $name, source => $source };
}

my $shared = ['a repeated shared reference'];
my $data   = {
    text     => "Sereal \x{263a}",    binary   => "\0\xff",   positive  => 123456,
    negative => -123456,              fraction => 1.23456789, undefined => undef,
    aliases  => [ $shared, $shared ], object   => bless( { value => 42 }, 'KaitaiFixture' ),
    regexp   => qr/fixture/i,         padding  => 'ABCD' x 100,
};

for my $version ( 1 .. 7 ) {
    for my $compression ( 0 .. 3 ) {
        next if $compression == SRL_ZLIB && $version < 3;
        next if $compression == SRL_ZSTD && $version < 4;
        my %options = (
            protocol_version   => $version, compress  => $compression,
            compress_threshold => 0,        sort_keys => 1,
        );
        my $encoder = Sereal::Encoder->new( \%options );
        my $packet  = $encoder->encode($data);
        Sereal::Decoder->new->decode($packet);    # Confirm real packets are accepted.
        save_packet( "v$version compression=$compression", $packet );
        if ( $version >= 6 ) {
            for my $mode ( 1 .. 3 ) {
                my $protected = Sereal::Encoder->new( {
                        %options, checksum_mode => $mode, checksum_key => 'k' x 16,
                    } )->encode($data);
                Sereal::Decoder->new( { checksum_key => 'k' x 16 } )->decode($protected);
                save_packet( "v$version compression=$compression checksum=$mode", $protected );
            }
        }
    }
}

save_packet( 'user header',        Sereal::Encoder->new->encode( $data, { route => 'test' } ) );
save_packet( 'v-string reference', Sereal::Encoder->new->encode( \v01.002.003 ) );
my $header = Sereal::Encoder->new( { protocol_version => 7, compress => 0 } )->encode(0);
chop $header;    # Remove the small-integer zero tag, retaining the real header.
save_packet( 'uint64 maximum', $header . chr(32) . ( "\xff" x 9 ) . "\x01" );
save_packet( 'v7 declaration', $header . "\x3e\x01\x03\x01\x01\x10\x00" );

# Existing packets exercise a much wider range of tags and combinations
# without depending on which values the current Encoder happens to choose.
my $corpus =
    File::Spec->catdir( $RealBin, '..', '..', 'Perl', 'Decoder', 't', 'data', 'packet_corpus' );
for my $version ( 1 .. 6 ) {
    my $source = "roundtrip-v$version-plain";
    for my $name ( packet_names( $corpus, $source ) ) {
        save_packet( $name, read_packet( $corpus, $source, $name ), $source );
    }
}

open my $manifest, '>:raw', File::Spec->catfile( $output, 'manifest.json' ) or die $!;
print {$manifest} JSON::PP->new->utf8->canonical->pretty->encode( \@manifest ) or die $!;
close $manifest                                                                or die $!;
say 'Wrote ', scalar(@manifest), " packets to $output";
