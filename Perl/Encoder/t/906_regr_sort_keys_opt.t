#!perl
use strict;
use warnings;
use File::Spec;
use Hash::Util qw(lock_keys);
use lib File::Spec->catdir(qw(t lib));

BEGIN {
    lib->import('lib')
        if !-d 't';
}

use Sereal::TestSet qw(:all);
use Sereal::Encoder qw(encode_sereal);
use Test::More;

my $have_dec = have_encoder_and_decoder();
plan skip_all => 'Sereal::Decoder not available or incompatible' unless $have_dec;

require Sereal::Decoder;
my $dec = Sereal::Decoder->new();

# 1. Deterministic ordering & roundtrip parity across stack/insertion-sort/heap/qsort sizes
for my $mode ( 1, 2, 3 ) {
    my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
    for my $n ( 0, 1, 2, 8, 12, 16, 17, 32, 64, 200 ) {
        my %h1 = map { ( sprintf( 'k_%04d', $_ ) => $_ ) } ( 0 .. $n - 1 );
        my %h2;
        $h2{ sprintf( 'k_%04d', $_ ) } = $_ for reverse( 0 .. $n - 1 );

        my $b1 = $enc->encode( \%h1 );
        my $b2 = $enc->encode( \%h2 );
        is( $b1, $b2, "sort_keys=$mode size=$n deterministic byte parity" );
        is_deeply( $dec->decode($b1), \%h1, "sort_keys=$mode size=$n roundtrips cleanly" );
    }
}

# 2. Hash::Util::lock_keys placeholders (PL_sv_placeholder must be skipped cleanly)
{
    my %locked = ( present => 1, extra => 2 );
    lock_keys( %locked, qw(present extra missing_a missing_b missing_c) );
    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
        my $pkt = $enc->encode( \%locked );
        is_deeply(
            $dec->decode($pkt), { present => 1, extra => 2 },
            "sort_keys=$mode skips PL_sv_placeholder entries"
        );
    }
}

# 3. HeKWASUTF8 (Latin-1 downgraded UTF-8 keys), raw vs UTF-8 tie-break, COPY & dedupe_strings
{
    my $k_lat1 = "\xe9";
    my $k_u8   = "\x{e9}";
    utf8::upgrade($k_u8);    # Perl HV stores this with HeKWASUTF8 on

    my $k_raw2 = "\xc3\xa9";        # 2 raw bytes matching UTF-8 encoding of "\x{e9}"
    my $k_raw3 = "\xe2\x98\x83";    # 3 raw bytes matching UTF-8 encoding of "\x{2603}"
    my $k_sym3 = "\x{2603}";        # HeKUTF8, 3 bytes

    for my $dedupe ( 0, 1 ) {
        for my $no_shared ( 0, 1 ) {
            for my $mode ( 1, 2, 3 ) {
                my $enc = Sereal::Encoder->new( {
                    sort_keys          => $mode,
                    dedupe_strings     => $dedupe,
                    no_shared_hashkeys => $no_shared,
                } );
                my %h_tie1 = (
                    $k_u8   => 'was_utf8',
                    $k_raw2 => 'raw_2bytes',
                    $k_raw3 => 'raw_3bytes',
                    $k_sym3 => 'utf8_3bytes',
                    'plain' => 'ascii',
                );
                my %h_tie2;
                $h_tie2{$_} = $h_tie1{$_} for reverse keys %h_tie1;

                my $p1 = $enc->encode( [ \%h_tie1, {%h_tie1} ] );
                my $p2 = $enc->encode( [ \%h_tie2, {%h_tie2} ] );
                is(
                    $p1, $p2,
                    "sort_keys=$mode dedupe=$dedupe no_shared=$no_shared raw-vs-UTF8 tie-break + HeKWASUTF8 parity"
                );
                my $dec_arr = $dec->decode($p1);
                is_deeply(
                    $dec_arr, [ \%h_tie1, \%h_tie1 ],
                    "sort_keys=$mode dedupe=$dedupe no_shared=$no_shared raw-vs-UTF8 roundtrip"
                );
                is(
                    $dec_arr->[0]{$k_lat1}, 'was_utf8',
                    "HeKWASUTF8 key survived sort_keys=$mode no_shared=$no_shared"
                );
                is(
                    $dec_arr->[0]{$k_raw2}, 'raw_2bytes',
                    "raw 2-byte key distinct from HeKWASUTF8 sort_keys=$mode"
                );
                is(
                    $dec_arr->[0]{$k_raw3}, 'raw_3bytes',
                    "raw 3-byte key distinct from UTF8 key sort_keys=$mode"
                );
                is(
                    $dec_arr->[0]{$k_sym3}, 'utf8_3bytes',
                    "UTF8 3-byte key distinct from raw sort_keys=$mode"
                );
            }
        }
    }
}

# 4. Active each() iterator must be preserved (including real HvLAZYDEL) across sorted encodes
{
    my %iter = map { ( "key_$_" => $_ ) } ( 1 .. 10 );
    my @before;
    for ( 1 .. 3 ) {
        my ($k) = each %iter;
        push @before, $k;
    }
    delete $iter{ $before[-1] };    # active HvLAZYDEL entry on current eiter!
    my %expected_rem = map { ( "key_$_" => $_ ) } grep { "key_$_" ne $before[-1] } ( 1 .. 10 );

    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
        my $pkt = $enc->encode( \%iter );
        is_deeply(
            $dec->decode($pkt), \%expected_rem,
            "sort_keys=$mode roundtrips during active HvLAZYDEL each()"
        );
    }

    my @after;
    while ( my ($k) = each %iter ) {
        push @after, $k;
    }
    my @remaining_before = @before[ 0 .. $#before - 1 ];
    is(
        scalar(@remaining_before) + scalar(@after), 9,
        'active HvLAZYDEL each() iterator yields remaining keys without reset'
    );
    is_deeply(
        [ sort @remaining_before, @after ], [ sort keys %expected_rem ],
        'active HvLAZYDEL each() yielded every non-deleted key exactly once'
    );
}

# 5. Deeply nested sorted hashes (depth 4000 on POSIX, 1000 on small-stack OSes)
{
    my $deep_depth = ( $^O eq 'cygwin' || $^O eq 'MSWin32' ) ? 1000 : 4000;
    if ( $^O eq 'MSWin32' ) {

        # The default limit follows the thread's stack: stay below it.
        my $probe = {};
        $probe = { next => $probe } for 1 .. 10_000;
        eval { Sereal::Encoder->new( { sort_keys => 1 } )->encode($probe) };
        my ($limit) = $@ =~ /maximum recursion depth \((\d+)\)/;
        $deep_depth = $limit - 2 if $limit && $limit - 2 < $deep_depth;
    }
    my $deep = { leaf => 42 };
    for my $i ( 1 .. $deep_depth ) {
        $deep = { a => $i, next => $deep, z => 'tail' };
    }
    for my $mode ( 1, 2 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
        my $pkt = $enc->encode($deep);
        my $got = $dec->decode($pkt);
        is( $got->{a}, $deep_depth, "sort_keys=$mode depth-$deep_depth nested hash root ok" );
    }
}

# 6. Tied hashes, overloaded UTF-8 tied keys, and FREEZE hash-mutation detection
{

    package Local::SortKeysTiedHash;
    require Tie::Hash;
    our @ISA = ('Tie::StdHash');
}
{

    package Local::SortKeysTiedIterKeyObj;
    use overload '""' => sub { $_[0]->{s} }, fallback => 1;
    sub new { bless { s => $_[1] }, $_[0] }
}
{

    package Local::SortKeysTiedOverloadHash;
    sub TIEHASH  { bless { keys => [ $_[1], 'plain' ], vals => [ 10, 20 ] }, $_[0] }
    sub FIRSTKEY { $_[0]->{idx} = 0; return $_[0]->{keys}[0] }

    sub NEXTKEY {
        my $i = ++$_[0]->{idx}; return $i < @{ $_[0]->{keys} } ? $_[0]->{keys}[$i] : undef;
    }

    sub FETCH {
        my ( $self, $k ) = @_;
        for my $i ( 0 .. $#{ $self->{keys} } ) {
            return $self->{vals}[$i] if "$self->{keys}[$i]" eq "$k";
        }
        return undef;
    }
    sub EXISTS { defined $_[0]->FETCH( $_[1] ) }
    sub SCALAR { scalar @{ $_[0]->{keys} } }
}
{

    package Local::SortKeysFreezeMutate;
    our $TARGET;

    sub FREEZE {
        my ($self) = @_;
        if ($TARGET) {
            if ( $self->{swap_key} ) {
                delete $TARGET->{ $self->{swap_key} };
                $TARGET->{ $self->{new_key} } = 99;
            }
            else {
                $TARGET->{injected} = 99;
            }
        }
        return $self->{id};
    }
}

{
    my %tied;
    tie %tied, 'Local::SortKeysTiedHash';
    %tied = ( b => 2, a => 1, c => 3 );
    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
        my $pkt = $enc->encode( \%tied );
        is_deeply(
            $dec->decode($pkt), { a => 1, b => 2, c => 3 },
            "sort_keys=$mode tied hash roundtrips"
        );
    }

    # Tied hash returning an overloaded reference whose "" returns UTF-8 string
    my $u8_obj = Local::SortKeysTiedIterKeyObj->new("caf\x{e9}_\x{2603}");
    my %tied_u8;
    tie %tied_u8, 'Local::SortKeysTiedOverloadHash', $u8_obj;
    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );
        my $pkt = $enc->encode( \%tied_u8 );
        my $got = $dec->decode($pkt);
        is_deeply(
            $got, { "caf\x{e9}_\x{2603}" => 10, plain => 20 },
            "sort_keys=$mode tied overloaded UTF-8 key roundtrips"
        );
        my ($got_u8_key) = grep { /caf/ } keys %$got;
        ok( utf8::is_utf8($got_u8_key), "sort_keys=$mode tied overloaded key preserves SvUTF8" );
    }

    for my $mode ( 1, 2 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode, freeze_callbacks => 1 } );
        my %mut = (
            a => bless( { id => 1 }, 'Local::SortKeysFreezeMutate' ),
            b => 2,
        );
        local $Local::SortKeysFreezeMutate::TARGET = \%mut;
        eval { $enc->encode( \%mut ); 1 };
        like(
            $@, qr/modified during encoding/i,
            "sort_keys=$mode detects hash grow inside FREEZE callback"
        );

        # Same-size mutation (delete + insert preserving HvUSEDKEYS / HvMAX / HvARRAY)
        my %mut_same = (
            a => bless(
                { id => 1, swap_key => 'b', new_key => 'c' }, 'Local::SortKeysFreezeMutate'
            ),
            b => 2,
        );
        local $Local::SortKeysFreezeMutate::TARGET = \%mut_same;
        eval { $enc->encode( \%mut_same ); 1 };
        like(
            $@, qr/modified during encoding/i,
            "sort_keys=$mode detects same-size hash swap inside FREEZE callback"
        );

        # Same-size mutation on OUTER hash triggered from NESTED hash (remaining outer key swaps)
        my %mut_outer = (
            aa_nested => {
                trigger => bless(
                    { id => 1, swap_key => 'zzzzzzzzzz', new_key => 'yyyyyyyyyy' },
                    'Local::SortKeysFreezeMutate'
                ),
            },
            zzzzzzzzzz => 2,
        );
        local $Local::SortKeysFreezeMutate::TARGET = \%mut_outer;
        eval { $enc->encode( \%mut_outer ); 1 };
        like(
            $@, qr/modified during encoding/i,
            "sort_keys=$mode detects outer hash same-size swap from nested FREEZE"
        );
    }
}

# 7. Embedded NUL keys, weakref'd (non-tied SvMAGICAL) hash, and all-placeholder locked hash
{
    use Scalar::Util qw(weaken);
    for my $mode ( 1, 2, 3 ) {
        my $enc  = Sereal::Encoder->new( { sort_keys => $mode } );
        my $nul1 = { "a\0c" => 3, "a"    => 1, "a\0b" => 2 };
        my $nul2 = { "a\0b" => 2, "a\0c" => 3, "a"    => 1 };
        my $p1   = $enc->encode($nul1);
        my $p2   = $enc->encode($nul2);
        is( $p1, $p2, "sort_keys=$mode embedded NUL keys deterministic" );
        is_deeply( $dec->decode($p1), $nul1, "sort_keys=$mode embedded NUL keys roundtrip" );

        # Weakref'd hash (SvMAGICAL via backref magic, not tied)
        my $wh = { z => 1, a => 2, m => 3 };
        my $wr = $wh;
        weaken($wr);
        my $wpkt = $enc->encode( [ $wh, $wr ] );
        is_deeply(
            $dec->decode($wpkt), [ $wh, $wh ],
            "sort_keys=$mode weakref'd SvMAGICAL hash roundtrips"
        );

        # All-placeholder empty locked hash (HvUSEDKEYS == 0, buckets contain PL_sv_placeholder)
        my %all_ph;
        lock_keys( %all_ph, qw(only_a only_b only_c) );
        my $phpkt = $enc->encode( \%all_ph );
        is_deeply(
            $dec->decode($phpkt), {},
            "sort_keys=$mode all-placeholder locked hash encodes as empty hash"
        );
    }
}

# 8. Tied hashes returning >= 2 non-PV keys (IVs, NVs, undef) under sort_keys => 1, 2, 3
{

    package Local::SortKeysNonPVTiedHash;

    sub TIEHASH {
        my ( $class, $keys ) = @_;
        return bless { k => [@$keys], i => 0 }, $class;
    }
    sub FIRSTKEY { $_[0]->{i} = 0; return $_[0]->{k}[0] }

    sub NEXTKEY {
        my $i = ++$_[0]->{i};
        return $i < @{ $_[0]->{k} } ? $_[0]->{k}[$i] : undef;
    }
    sub FETCH  { return defined $_[1] ? "val_$_[1]" : 'val_undef' }
    sub EXISTS { 1 }
    sub SCALAR { return scalar @{ $_[0]->{k} } }
}
{
    my %tied_iv;
    tie %tied_iv, 'Local::SortKeysNonPVTiedHash', [ 123, 456, 7 ];
    my %tied_nv;
    tie %tied_nv, 'Local::SortKeysNonPVTiedHash', [ 1.5, 2.25, 0.5 ];

    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode } );

        my $piv = $enc->encode( \%tied_iv );
        is_deeply(
            $dec->decode($piv),
            { '123' => 'val_123', '456' => 'val_456', '7' => 'val_7' },
            "sort_keys=$mode tied hash with multiple IV keys encodes safely"
        );

        my $pnv = $enc->encode( \%tied_nv );
        is_deeply(
            $dec->decode($pnv),
            { '1.5' => 'val_1.5', '2.25' => 'val_2.25', '0.5' => 'val_0.5' },
            "sort_keys=$mode tied hash with multiple NV keys encodes safely"
        );
    }

    # Tied hash returning mixed IV + NV + shared PV under sort_keys => 1 matches canonical plain hash bytes
    my %tied_mix;
    tie %tied_mix, 'Local::SortKeysNonPVTiedHash', [ 9, 'alpha', 100 ];
    my $plain_mix = { 9 => 'val_9', alpha => 'val_alpha', 100 => 'val_100' };
    my $enc1      = Sereal::Encoder->new( { sort_keys => 1 } );
    is_deeply(
        $dec->decode( $enc1->encode( \%tied_mix ) ), $plain_mix,
        'sort_keys=1 tied mixed IV/PV keys roundtrip'
    );
    my $enc1c = Sereal::Encoder->new( { sort_keys => 1, canonical_refs => 1 } );
    is(
        $enc1c->encode( \%tied_mix ), $enc1c->encode($plain_mix),
        'sort_keys=1 tied non-PV keys match canonical plain hash bytes'
    );
}

# 9. Fresh anonymous hashes where FREEZE calls keys %$h (hv_auxinit Renews HvARRAY on Perl <= 5.34)
{

    package Local::SortKeysFreezeKeysIter;
    our $TARGET;
    our $MODE = 'none';

    sub FREEZE {
        my ($self) = @_;
        if ($TARGET) {
            my @k = keys %$TARGET;
            if ( $MODE eq 'delete' ) {
                my ($victim) = grep { $_ ne $self->{key} } sort @k;
                delete $TARGET->{$victim};
            }
            elsif ( $MODE eq 'replace' ) {
                my ($victim) = grep { $_ ne $self->{key} } sort @k;
                delete $TARGET->{$victim};
                $TARGET->{'z_replacement'} = 99;
            }
        }
        return $self->{key};
    }

    sub THAW {
        my ( $class, undef, $key ) = @_;
        return bless { key => $key }, $class;
    }
}
{
    my $thaw_dec = Sereal::Decoder->new();
    for my $mode ( 1, 2, 3 ) {
        my $enc = Sereal::Encoder->new( { sort_keys => $mode, freeze_callbacks => 1 } );

        my $make_fresh = sub {
            return {
                map {
                    my $k = sprintf 'k_%02d', $_;
                    ( $k => bless { key => $k }, 'Local::SortKeysFreezeKeysIter' );
                } 1 .. 12
            };
        };

        {
            my $fresh = $make_fresh->();
            local $Local::SortKeysFreezeKeysIter::TARGET = $fresh;
            local $Local::SortKeysFreezeKeysIter::MODE   = 'none';
            my $pkt = eval { $enc->encode($fresh) };
            is(
                $@, '',
                "sort_keys=$mode fresh anon hash calling keys %\$h in FREEZE encodes cleanly"
            );
            is_deeply(
                $thaw_dec->decode($pkt), $fresh,
                "sort_keys=$mode fresh anon hash roundtrips after keys %\$h"
            );
        }

        {
            my $fresh_del = $make_fresh->();
            local $Local::SortKeysFreezeKeysIter::TARGET = $fresh_del;
            local $Local::SortKeysFreezeKeysIter::MODE   = 'delete';
            eval { $enc->encode($fresh_del); 1 };
            like(
                $@, qr/modified during encoding/i,
                "sort_keys=$mode fresh anon hash detects delete after keys %\$h"
            );
        }

        {
            my $fresh_rep = $make_fresh->();
            local $Local::SortKeysFreezeKeysIter::TARGET = $fresh_rep;
            local $Local::SortKeysFreezeKeysIter::MODE   = 'replace';
            eval { $enc->encode($fresh_rep); 1 };
            like(
                $@, qr/modified during encoding/i,
                "sort_keys=$mode fresh anon hash detects replace after keys %\$h"
            );
        }
    }
}

done_testing();
