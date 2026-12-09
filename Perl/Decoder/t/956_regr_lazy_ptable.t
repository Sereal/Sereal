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

use Sereal::TestSet            qw(:all);
use Sereal::Decoder            qw(decode_sereal sereal_decode_with_object);
use Sereal::Decoder::Constants qw(:all);
use Test::More;

my $have_enc = have_encoder_and_decoder();

# 1. Ref-free one-shot functional and OO decodes (ref_seenhash stays NULL)
my $hdr4        = Header(4);
my @raw_reffree = (
    [ 'small int',    $hdr4 . chr(5),                                      5 ],
    [ 'empty string', $hdr4 . chr(SRL_HDR_SHORT_BINARY_LOW),               '' ],
    [ 'short binary', $hdr4 . chr( SRL_HDR_SHORT_BINARY_LOW + 3 ) . 'abc', 'abc' ],
    [
        'small array', $hdr4 . chr( SRL_HDR_ARRAYREF_LOW + 3 ) . chr(1) . chr(2) . chr(3),
        [ 1, 2, 3 ]
    ],
    [
        'small hash',
        $hdr4 . chr( SRL_HDR_HASHREF_LOW + 1 ) . chr( SRL_HDR_SHORT_BINARY_LOW + 1 ) . 'k' . chr(7),
        { k => 7 }
    ],
);

for my $case (@raw_reffree) {
    my ( $label, $pkt, $expected ) = @$case;
    is_deeply( decode_sereal($pkt), $expected, "one-shot functional ref-free: $label" );
    my $dec = Sereal::Decoder->new();
    is_deeply( $dec->decode($pkt), $expected, "fresh OO ref-free: $label" );
}

# 2. Malformed REFP and ALIAS pointing to valid past untracked tags when no item
#    has ever been tracked (ref_seenhash == NULL)
my @bad_backrefs = ( [
        'REFP with empty ref_seenhash',
        $hdr4 . chr( SRL_HDR_ARRAYREF_LOW + 2 ) . chr(1) . chr(SRL_HDR_REFP) . chr(2)
    ],
    [
        'ALIAS inside array with empty ref_seenhash',
        $hdr4 . chr( SRL_HDR_ARRAYREF_LOW + 2 ) . chr(1) . chr(SRL_HDR_ALIAS) . chr(2)
    ],
);

for my $bad (@bad_backrefs) {
    my ( $label, $pkt ) = @$bad;
    eval { decode_sereal($pkt); 1 };
    like( $@, qr/references an unknown item/, "one-shot croaks cleanly: $label" );

    my $fresh = Sereal::Decoder->new();
    eval { $fresh->decode($pkt); 1 };
    like( $@, qr/references an unknown item/, "OO fresh croaks cleanly: $label" );
}

# 3. Reusable decoder alternating ref-free, tracked/cyclic/weakref, and malformed inputs
my $reuse = Sereal::Decoder->new();
is_deeply(
    $reuse->decode( $raw_reffree[3][1] ), [ 1, 2, 3 ],
    'reuse step 1: ref-free before any PTABLE alloc'
);

# Tracked shared scalar inside array: ARRAYREF_2 [ TRACK(SHORT_BINARY "hi"), ALIAS(ofs=2) ]
my $tracked_alias_pkt =
      $hdr4
    . chr( SRL_HDR_ARRAYREF_LOW + 2 )
    . chr( SRL_HDR_SHORT_BINARY_LOW + 2 | SRL_HDR_TRACK_FLAG ) . 'hi'
    . chr(SRL_HDR_ALIAS)
    . chr(2);
my $aliased = $reuse->decode($tracked_alias_pkt);
is_deeply( $aliased, [ 'hi', 'hi' ], 'reuse step 2: tracked ALIAS allocates lazily and decodes' );
$aliased->[0] = 'changed';
is( $aliased->[1], 'changed', 'reuse step 2: ALIAS preserves Perl aliasing' );

# Back to ref-free on the same reusable decoder (cleared ref_seenhash must not retain old offsets)
is_deeply(
    $reuse->decode( $raw_reffree[4][1] ), { k => 7 },
    'reuse step 3: ref-free after tracked'
);
eval { $reuse->decode( $bad_backrefs[0][1] ); 1 };
like(
    $@, qr/references an unknown item/,
    'reuse step 4: cleared ref_seenhash does not match old offset'
);

# Tracked REFP self-cycle: REFN(TRACK(ARRAY(1))) [ REFP(ofs=2) ]
my $cycle_pkt =
      $hdr4
    . chr(SRL_HDR_REFN)
    . chr( SRL_HDR_ARRAY | SRL_HDR_TRACK_FLAG )
    . chr(1)
    . chr(SRL_HDR_REFP)
    . chr(2);
my $cycle = $reuse->decode($cycle_pkt);
is(
    refaddr( $cycle->[0] ), refaddr($cycle),
    'reuse step 5: self-referential REFP works after clear'
);
@$cycle = ();    # break cycle before scope exit

SKIP: {
    skip 'Sereal::Encoder not available for full THAW / weakref lazy-PTABLE tests', 8
        unless $have_enc;

    require Sereal::Encoder;
    my $enc = Sereal::Encoder->new( { freeze_callbacks => 1 } );

    {

        package Local::LazyPTableThaw;
        our $REUSE_DEC;
        our $INNER_REF_FREE;
        our $INNER_TRACKED;

        sub FREEZE { return $_[0]->{kind} }

        sub THAW {
            my ( $class, undef, $kind ) = @_;

            # Exercise srl_build_decoder_struct_alike clone inside THAW callback
            my $d_reffree = $REUSE_DEC->decode($INNER_REF_FREE);
            my $d_tracked = $REUSE_DEC->decode($INNER_TRACKED);
            return bless {
                kind    => $kind,
                reffree => $d_reffree,
                tracked => $d_tracked,
            }, $class;
        }
    }

    my $inner_rf   = $enc->encode( { x => [ 10, 20, 'ok' ] } );
    my $shared     = [ 1, 2, 3 ];
    my $inner_data = [ $shared, $shared, $shared ];
    weaken( $inner_data->[2] );
    my $inner_tr = $enc->encode($inner_data);

    $Local::LazyPTableThaw::INNER_REF_FREE = $inner_rf;
    $Local::LazyPTableThaw::INNER_TRACKED  = $inner_tr;

    # Outer packet with frozen object + ref-free & tracked outer variants
    my $outer_data = [
        bless( { kind => 'clone-check' }, 'Local::LazyPTableThaw' ),
        $shared,
        $shared,
    ];
    weaken( $outer_data->[2] );
    my $outer_pkt = $enc->encode($outer_data);

    for my $fresh_each ( 0, 1 ) {
        my $d = Sereal::Decoder->new();
        $Local::LazyPTableThaw::REUSE_DEC = $d;
        my $out =
            $fresh_each ? decode_sereal($outer_pkt) : sereal_decode_with_object( $d, $outer_pkt );
        is( $out->[0]{kind}, 'clone-check', "THAW alike clone ($fresh_each): outer thawed" );
        is_deeply(
            $out->[0]{reffree}, { x => [ 10, 20, 'ok' ] },
            "THAW alike clone ($fresh_each): inner ref-free decoded"
        );
        is(
            refaddr( $out->[0]{tracked}[0] ), refaddr( $out->[0]{tracked}[1] ),
            "THAW alike clone ($fresh_each): inner tracked REFP"
        );
        ok(
            isweak( $out->[0]{tracked}[2] ),
            "THAW alike clone ($fresh_each): inner weakref preserved"
        );
    }
}

done_testing();
