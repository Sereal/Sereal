#!perl
use strict;
use warnings;
use File::Spec;
use Scalar::Util qw(refaddr weaken isweak);
use lib File::Spec->catdir(qw(t lib));

BEGIN {
    lib->import('lib')
        if !-d 't';
}

use Sereal::TestSet qw(:all);
use Sereal::Encoder qw(
    encode_sereal
    SRL_SNAPPY
    SRL_ZLIB
    SRL_ZSTD
);
use Test::More;

my $have_dec = have_encoder_and_decoder();
plan skip_all => 'Sereal::Decoder not available or incompatible' unless $have_dec;

require Sereal::Decoder;
my $key = 'checksum_key_012';
my $dec = Sereal::Decoder->new( { checksum_key => $key } );

# 1. All checksum modes across uncompressed & all compressors + incompressible/below-threshold fallback
for my $mode (qw(v1 v2 v3)) {
    for my $comp ( undef, SRL_SNAPPY, SRL_ZLIB, SRL_ZSTD ) {
        my %opts = (
            protocol_version => 6,
            checksum_mode    => $mode,
            checksum_key     => $key,
        );
        if ( defined $comp ) {
            $opts{compress}           = $comp;
            $opts{compress_threshold} = 64;
        }
        my $enc = Sereal::Encoder->new( \%opts );

        # Small (below compress_threshold) -> medium (~1 KB) -> incompressible random-like
        my $small  = { ok => 1 };
        my $medium = { map { ( "key_$_" => "repetitive_payload_" x 3 ) } ( 1 .. 25 ) };
        srand(42);
        my $incomp = join( '', map { chr( int( rand(256) ) ) } ( 1 .. 500 ) );

        for my $case ( [ small => $small ], [ medium => $medium ], [ incomp => $incomp ] ) {
            my ( $cname, $data ) = @$case;
            my $comp_name = defined($comp) ? $comp : 'none';
            my $pkt_oo    = $enc->encode($data);
            my $pkt_fn    = encode_sereal( $data, \%opts );
            my $got_oo    = $dec->decode($pkt_oo);
            my $got_fn    = $dec->decode($pkt_fn);
            is_deeply(
                $got_oo, $data,
                "mode=$mode comp=$comp_name $cname OO roundtrip + verified checksum"
            );
            is_deeply(
                $got_fn, $data,
                "mode=$mode comp=$comp_name $cname fn roundtrip + verified checksum"
            );

            # Corrupted payload byte must fail verification
            my $bad = $pkt_oo;
            substr( $bad, -1, 1, chr( ord( substr( $bad, -1, 1 ) ) ^ 0x01 ) );
            eval { $dec->decode($bad); 1 };
            like( $@, qr/checksum/i, "mode=$mode comp=$comp_name $cname rejects bitflip" );
        }
    }
}

# 2. Reusable encoder across payload length varint boundaries (1B -> 2B -> 3B -> 1B -> 2B)
#    plus explicit wire-level canonical minimal varint check & user headers
sub parse_v6_envelope {
    my ($pkt) = @_;
    die "short packet" unless length($pkt) >= 6;
    my $ofs     = 5;    # magic(4) + ver/flags(1)
    my $hdr_len = 0;
    my $shift   = 0;
    while (1) {
        my $b = ord( substr( $pkt, $ofs++, 1 ) );
        $hdr_len |= ( $b & 0x7f ) << $shift;
        last unless $b & 0x80;
        $shift += 7;
    }
    $ofs += $hdr_len;
    my $csum_ver = ord( substr( $pkt, $ofs++, 1 ) );
    my $tag_len  = 0;
    $shift = 0;
    while (1) {
        my $b = ord( substr( $pkt, $ofs++, 1 ) );
        $tag_len |= ( $b & 0x7f ) << $shift;
        last unless $b & 0x80;
        $shift += 7;
    }
    $ofs += $tag_len;
    my $plen_start = $ofs;
    my $plen       = 0;
    $shift = 0;
    while (1) {
        my $b = ord( substr( $pkt, $ofs++, 1 ) );
        $plen |= ( $b & 0x7f ) << $shift;
        last unless $b & 0x80;
        $shift += 7;
    }
    my $plen_varint = substr( $pkt, $plen_start, $ofs - $plen_start );
    my $actual_rest = length($pkt) - $ofs;
    return ( $csum_ver, $tag_len, $plen, $plen_varint, $actual_rest );
}

for my $mode (qw(v1 v3)) {
    my $enc = Sereal::Encoder->new(
        { protocol_version => 6, checksum_mode => $mode, checksum_key => $key } );
    for my $len ( 10, 120, 121, 122, 125, 126, 127, 16375, 16376, 16380, 16385, 5, 400, 30000, 1 ) {
        my $s   = 'x' x $len;
        my $pkt = $enc->encode($s);
        is( $dec->decode($pkt), $s, "payload boundary transition len=$len ($mode)" );

        my ( $cver, $tlen, $plen, $pv, $rest ) = parse_v6_envelope($pkt);
        is( $plen, $rest,         "wire payload_len matches trailing bytes len=$len ($mode)" );
        is( $pv,   varint($plen), "wire payload_len varint is canonical/minimal len=$len ($mode)" );

        my $hdr_data = { seq => $len, tag => 'hdr' };
        my $hpkt     = $enc->encode( $s, $hdr_data );
        my ( $got_hdr, $got_body );
        my $ret = $dec->decode_with_header( $hpkt, $got_body, $got_hdr );
        is( ref($ret), 'ARRAY', "header decode ok len=$len ($mode)" );
        is( $got_body, $s,      "header body ok len=$len ($mode)" );
        is_deeply( $got_hdr, $hdr_data, "header data ok len=$len ($mode)" );
    }
}

# 3. Backreferences (COPY/REFP/weakrefs) inside checksum envelope
{
    my $enc = Sereal::Encoder->new(
        { protocol_version => 6, checksum_mode => 'v3', checksum_key => $key, dedupe_strings => 1 }
    );
    for my $phase ( 'small', 'tiny', 'large' ) {
        my $shared = [ 'repeated_chunk_' x 5, 'repeated_chunk_' x 5 ];
        my $data   = [ $shared, $shared, $shared, 'repeated_chunk_' x 5 ];
        push @$data, ( 'pad_' . ( 'a' x 1000 ) ) x 20 if $phase eq 'large';
        $data = [ $shared, $shared, $shared ]         if $phase eq 'tiny';
        weaken( $data->[2] );

        my $pkt = $enc->encode($data);
        my $out = $dec->decode($pkt);
        is( refaddr( $out->[0] ), refaddr( $out->[1] ), "$phase: REFP offset valid" );
        is( refaddr( $out->[0] ), refaddr( $out->[2] ), "$phase: WEAKEN target valid" );
        ok( isweak( $out->[2] ), "$phase: weakref preserved" );
        is( $out->[0][0], $out->[0][1], "$phase: dedupe COPY valid" );
    }
}

# 4. Protocol v7 + float_type => 'native' (declarations before payload) with checksums
for my $comp ( undef, SRL_ZSTD ) {
    my %opts = (
        protocol_version => 7,
        float_type       => 'native',
        checksum_mode    => 'v3',
        checksum_key     => $key,
        ( defined($comp) ? ( compress => $comp, compress_threshold => 0 ) : () ),
    );
    my $enc7 = Sereal::Encoder->new( \%opts );
    my $dec7 = Sereal::Decoder->new( { checksum_key => $key, allow_unknown_long_double => 1 } );
    my $data = { flt => 1.5, txt => 'v7_native_' x 20, small => 1.25 + 1e-18 };
    my $pkt  = $enc7->encode($data);
    my $out  = $dec7->decode($pkt);
    is(
        $out->{flt}, $data->{flt},
        "v7 float_type=native comp=" . ( defined($comp) ? $comp : 'none' ) . " flt ok"
    );
    is(
        $out->{txt}, $data->{txt},
        "v7 float_type=native comp=" . ( defined($comp) ? $comp : 'none' ) . " txt ok"
    );
    my $bad = $pkt;
    substr( $bad, -1, 1, chr( ord( substr( $bad, -1, 1 ) ) ^ 0x01 ) );
    eval { $dec7->decode($bad); 1 };
    like(
        $@, qr/checksum/i,
        "v7 float_type=native comp=" . ( defined($comp) ? $comp : 'none' ) . " rejects bitflip"
    );
}

# 5. Re-entrant $enc->encode(...) inside FREEZE callback with keyed checksums
{

    package ReentrantFreezeCsum;
    our $ENC;
    our $NESTED_PKT;
    sub new { my ( $c, $v ) = @_; bless { v => $v }, $c }

    sub FREEZE {
        my ($self) = @_;
        $NESTED_PKT = $ENC->encode( { nested => $self->{v} } );
        return { frozen => $self->{v} };
    }
    sub THAW { my ( $c, $s, $val ) = @_; return $c->new( $val->{frozen} ) }
}
{
    my $enc = Sereal::Encoder->new( {
        protocol_version => 6,
        checksum_mode    => 'v3',
        checksum_key     => $key,
        freeze_callbacks => 1,
    } );
    local $ReentrantFreezeCsum::ENC = $enc;
    local $ReentrantFreezeCsum::NESTED_PKT;
    my $outer_pkt = $enc->encode( { obj => ReentrantFreezeCsum->new('hello_reentrant') } );
    ok( defined $ReentrantFreezeCsum::NESTED_PKT, 'nested checksummed encode ran inside FREEZE' );
    my $dec_freeze = Sereal::Decoder->new( { checksum_key => $key } );
    is_deeply(
        $dec_freeze->decode($ReentrantFreezeCsum::NESTED_PKT),
        { nested => 'hello_reentrant' },
        'nested checksummed packet decodes and verifies'
    );
    my $outer_out = $dec_freeze->decode($outer_pkt);
    isa_ok( $outer_out->{obj}, 'ReentrantFreezeCsum' );
    is(
        $outer_out->{obj}{v}, 'hello_reentrant',
        'outer checksummed packet decodes and verifies after re-entrant FREEZE'
    );
}

done_testing();
