#!perl
use strict;
use warnings;
use File::Spec;
use Scalar::Util qw(refaddr);

use lib File::Spec->catdir(qw(t lib));

BEGIN {
    lib->import('lib')
        if !-d 't';
}

use Sereal::TestSet            qw(:all);
use Sereal::Decoder            qw(decode_sereal);
use Sereal::Decoder::Constants qw(:all);
use Test::More;

my $hdr2   = Header(2);
my $hdr6   = Header(6);
my $iv_max = ~0 >> 1;

sub pack_short_bin {
    my ($s) = @_;
    my $len = length($s);
    die "too long for SHORT_BINARY: $len" if $len > 31;
    return chr( SRL_HDR_SHORT_BINARY_LOW + $len ) . $s;
}

sub pack_hashref {
    my (@pairs) = @_;
    my $n = scalar @pairs;
    if ( $n <= 15 ) {
        return chr( SRL_HDR_HASHREF_LOW + $n ) . join( '', @pairs );
    }
    return chr(SRL_HDR_REFN) . chr(SRL_HDR_HASH) . varint($n) . join( '', @pairs );
}

sub pack_plain_hash {
    my (@pairs) = @_;
    my $n = scalar @pairs;
    return chr(SRL_HDR_REFN) . chr(SRL_HDR_HASH) . varint($n) . join( '', @pairs );
}

my $native_double = pack( 'd', 1.25 );

# 1. All untracked leaf fast-path value types inside both HASHREF_n and REFN+HASH
{
    my @pairs = (
        k_zero    => chr(0),
        k_pos15   => chr(15),
        k_neg1    => chr(31),
        k_neg16   => chr(16),
        k_var128  => chr(SRL_HDR_VARINT) . varint(128),
        k_var_max => chr(SRL_HDR_VARINT) . varint($iv_max),
        k_uv_big  => chr(SRL_HDR_VARINT) . varint( ~0 ),
        k_sb0     => pack_short_bin(''),
        k_sb5     => pack_short_bin('hello'),
        k_dbl     => chr(SRL_HDR_DOUBLE) . $native_double,
        k_undef   => chr(SRL_HDR_UNDEF),
        k_cundef  => chr(SRL_HDR_CANONICAL_UNDEF),
    );
    my $expected = {
        k_zero    => 0,
        k_pos15   => 15,
        k_neg1    => -1,
        k_neg16   => -16,
        k_var128  => 128,
        k_var_max => $iv_max,
        k_uv_big  => ~0,
        k_sb0     => '',
        k_sb5     => 'hello',
        k_dbl     => 1.25,
        k_undef   => undef,
        k_cundef  => undef,
    };

    my @enc_pairs =
        map { pack_short_bin( $pairs[ 2 * $_ ] ) . $pairs[ 2 * $_ + 1 ] } ( 0 .. $#pairs / 2 );
    is_deeply(
        decode_sereal( $hdr6 . pack_hashref(@enc_pairs) ), $expected,
        'HASHREF_n leaf fast path'
    );
    is_deeply(
        decode_sereal( $hdr6 . pack_plain_hash(@enc_pairs) ), $expected,
        'REFN+HASH leaf fast path'
    );

    # 20-entry REFN+HASH (> HASHREF_15) with mixed leaf + non-leaf + tracked COPY/ALIAS values
    my @large_kv = (
        pack_short_bin('tracked_str')
            . chr( ( SRL_HDR_SHORT_BINARY_LOW + 3 ) | SRL_HDR_TRACK_FLAG ) . 'foo',
        pack_short_bin('nested_arr') . chr( SRL_HDR_ARRAYREF_LOW + 2 ) . chr(1) . chr(2),
        pack_short_bin('bool_true') . chr(SRL_HDR_TRUE),
        pack_short_bin('bool_false') . chr(SRL_HDR_FALSE),
        pack_short_bin('utf8_val') . chr(SRL_HDR_STR_UTF8) . varint(2) . "\xc3\xa9",
    );
    my %large_exp = (
        tracked_str => 'foo',
        nested_arr  => [ 1, 2 ],
        bool_true   => !!1,
        bool_false  => !!0,
        utf8_val    => "\x{e9}",
    );
    for my $i ( 1 .. 15 ) {
        push @large_kv, pack_short_bin("leaf_$i") . chr($i);
        $large_exp{"leaf_$i"} = $i;
    }
    is_deeply(
        decode_sereal( $hdr6 . pack_hashref(@large_kv) ), \%large_exp,
        '20-entry mixed leaf and non-leaf hash'
    );
}

# 2. CANONICAL_UNDEF proto_version < 3 check inside hash leaf fast path
{
    my $pkt = $hdr2 . pack_hashref( pack_short_bin('bad') . chr(SRL_HDR_CANONICAL_UNDEF) );
    eval { decode_sereal($pkt); 1 };
    like(
        $@, qr/CANONICAL_UNDEF tag requires protocol version 3/,
        'CANONICAL_UNDEF rejected in v2 hash'
    );
}

# 3. Options parity: set_readonly, set_readonly_scalars, alias_smallint, alias_varint_under, use_undef, validate_utf8
{
    my $pkt = $hdr6 . pack_hashref(
        pack_short_bin('a') . chr(5),
        pack_short_bin('b') . chr(SRL_HDR_VARINT) . varint(12),
        pack_short_bin('c') . pack_short_bin('ro'),
        pack_short_bin('d') . chr(SRL_HDR_UNDEF),
    );
    my $dec_ro = Sereal::Decoder->new(
        { set_readonly => 1, alias_smallint => 1, alias_varint_under => 16, use_undef => 1 } );
    my $h = $dec_ro->decode($pkt);
    ok( Internals::SvREADONLY(%$h),         'set_readonly sets hash readonly' );
    ok( Internals::SvREADONLY( $h->{c} ),   'set_readonly sets leaf short_binary readonly' );
    ok( exists $h->{d} && !defined $h->{d}, 'use_undef entry present and undef in readonly hash' );
    eval { $h->{a} = 99; 1 };
    like( $@, qr/Modification of a read-only value/, 'alias_smallint value in hash is readonly' );
    eval { $h->{b} = 99; 1 };
    like(
        $@, qr/Modification of a read-only value/,
        'alias_varint_under value in hash is readonly'
    );

    my $dec_uu = Sereal::Decoder->new( { use_undef => 1 } );
    my $hu     = $dec_uu->decode($pkt);
    ok( exists $hu->{d} && !defined $hu->{d}, 'use_undef entry present and undef' );
    eval { $hu->{d} = 1; 1 };
    like(
        $@, qr/Modification of (?:a read-only|non-creatable hash) value/,
        'use_undef aliases PL_sv_undef sentinel in hash'
    );

    my $bad_utf8_val_pkt =
        $hdr6 . pack_hashref( pack_short_bin('u') . chr(SRL_HDR_STR_UTF8) . varint(1) . "\xff" );
    my $dec_utf8 = Sereal::Decoder->new( { validate_utf8 => 1 } );
    eval { $dec_utf8->decode($bad_utf8_val_pkt); 1 };
    like( $@, qr/Invalid UTF8/, 'validate_utf8 rejects invalid UTF8 hash value cleanly' );
}

# 4. Duplicate-key detection (literal, COPY key, and duplicate over use_undef PL_sv_undef)
{
    my $dup_lit = $hdr6 . pack_hashref(
        pack_short_bin('dup') . chr(1),
        pack_short_bin('dup') . chr(2),
    );
    eval { decode_sereal($dup_lit); 1 };
    like( $@, qr/duplicate key 'dup' in hash/, 'literal duplicate key croaks' );

    my $dup_undef = $hdr6 . pack_hashref(
        pack_short_bin('u') . chr(SRL_HDR_UNDEF),
        pack_short_bin('u') . chr(3),
    );
    my $dec_use_undef = Sereal::Decoder->new( { use_undef => 1 } );
    eval { $dec_use_undef->decode($dup_undef); 1 };
    like( $@, qr/duplicate key 'u' in hash/, 'duplicate key over use_undef PL_sv_undef croaks' );

    # HASHREF_2 where key1="dupkey" (at body ofs 2, total 7 bytes), val1=1, key2=COPY(2), val2=2
    my $dup_copy =
          $hdr6
        . chr( SRL_HDR_HASHREF_LOW + 2 )
        . pack_short_bin('dupkey')
        . chr(1)
        . chr(SRL_HDR_COPY)
        . chr(2)
        . chr(2);
    eval { decode_sereal($dup_copy); 1 };
    like( $@, qr/duplicate key 'dupkey' in hash/, 'COPY duplicate key croaks' );
}

# 5. Truncated and over-limit leaf values (HeVAL initialized to &PL_sv_undef before leaf decode)
{
    my $over_str = $hdr6 . pack_hashref(
        pack_short_bin('ok') . chr(1),
        pack_short_bin('big') . pack_short_bin('0123456789'),
    );
    my $dec_max_str = Sereal::Decoder->new( { max_string_length => 5 } );
    eval { $dec_max_str->decode($over_str); 1 };
    like(
        $@, qr/Got input string with length 10, configured maximum is 5/,
        'max_string_length enforced cleanly in hash leaf fast path'
    );

    my $trunc_str = $hdr6 . pack_hashref(
        pack_short_bin('a') . chr(1),
        pack_short_bin('b') . chr( SRL_HDR_SHORT_BINARY_LOW + 10 ) . 'ab',
    );
    eval { decode_sereal($trunc_str); 1 };
    like( $@, qr/Unexpected termination of packet/, 'truncated hash leaf string unwinds cleanly' );

    # max_recursion_depth parity: depth 2 outer -> hash -> leaf integer
    my $nested_leaf = $hdr6
        . pack_hashref( pack_short_bin('inner') . pack_hashref( pack_short_bin('leaf') . chr(1) ) );
    my $dec_d2 = Sereal::Decoder->new( { max_recursion_depth => 2 } );
    eval { $dec_d2->decode($nested_leaf); 1 };
    like(
        $@, qr/Reached recursion limit \(2\)/,
        'max_recursion_depth enforced on hash leaf values'
    );

    my $dec_d3 = Sereal::Decoder->new( { max_recursion_depth => 3 } );
    is_deeply(
        $dec_d3->decode($nested_leaf), { inner => { leaf => 1 } },
        'exact max_recursion_depth succeeds on hash leaf'
    );
}

# 6. 2-arg in-place decode croak paths must never leave HeVAL(he) == NULL in $out
{
    my @cases = ( {
            name => 'truncated SHORT_BINARY leaf',
            pkt  => $hdr6 . pack_hashref(
                pack_short_bin('ok') . chr(7),
                pack_short_bin('bad') . chr( SRL_HDR_SHORT_BINARY_LOW + 10 ) . 'ab',
            ),
            err => qr/Unexpected termination of packet/,
        },
        {
            name => 'max_string_length exceeded on SHORT_BINARY leaf',
            pkt  => $hdr6 . pack_hashref(
                pack_short_bin('ok') . chr(7),
                pack_short_bin('bad') . pack_short_bin('0123456789'),
            ),
            opt => { max_string_length => 5 },
            err => qr/Got input string with length 10, configured maximum is 5/,
        },
        {
            name => 'truncated VARINT leaf',
            pkt  => $hdr6 . pack_hashref(
                pack_short_bin('ok') . chr(7),
                pack_short_bin('bad') . chr(SRL_HDR_VARINT) . "\x80",
            ),
            err => qr/end of packet reached before varint parsed/,
        },
        {
            name => 'truncated DOUBLE leaf',
            pkt  => $hdr6 . pack_hashref(
                pack_short_bin('ok') . chr(7),
                pack_short_bin('bad') . chr(SRL_HDR_DOUBLE) . "\x00\x00",
            ),
            err => qr/Unexpected termination of packet/,
        },
        {
            name => 'CANONICAL_UNDEF in proto v2 leaf',
            pkt  => $hdr2 . pack_hashref(
                pack_short_bin('ok') . chr(7),
                pack_short_bin('bad') . chr(SRL_HDR_CANONICAL_UNDEF),
            ),
            err => qr/CANONICAL_UNDEF tag requires protocol version 3/,
        },
    );

    for my $c (@cases) {
        my $opt = $c->{opt};
        my $dec = $opt ? Sereal::Decoder->new($opt) : Sereal::Decoder->new;

        my $out_oo;
        eval { $dec->decode( $c->{pkt}, $out_oo ); 1 };
        like( $@, $c->{err}, "OO 2-arg croaks cleanly: $c->{name}" );
        ok( ref($out_oo) eq 'HASH', "OO 2-arg output remains a valid HASH: $c->{name}" );
        my @vals_oo = values %$out_oo;
        my @keys_oo = keys %$out_oo;
        my %copy_oo;
        while ( my ( $k, $v ) = each %$out_oo ) {
            $copy_oo{$k} = $v;
        }
        is( scalar @keys_oo, scalar @vals_oo, "OO 2-arg keys/values intact: $c->{name}" );
        is( $out_oo->{ok},   7,               "OO 2-arg prior key intact: $c->{name}" );
        ok( !defined $copy_oo{bad}, "OO 2-arg partial key is definitely safe (undef): $c->{name}" );

        my $out_fn;
        eval {
            decode_sereal( $c->{pkt}, $opt || {}, $out_fn );
            1;
        };
        like( $@, $c->{err}, "functional 2-arg croaks cleanly: $c->{name}" );
        ok( ref($out_fn) eq 'HASH', "functional 2-arg output remains a valid HASH: $c->{name}" );
        my @vals_fn = values %$out_fn;
        my @keys_fn = keys %$out_fn;
        is( scalar @keys_fn, scalar @vals_fn, "functional 2-arg keys/values intact: $c->{name}" );
        is( $out_fn->{ok},   7,               "functional 2-arg prior key intact: $c->{name}" );
    }
}

# 7. set_readonly_scalars covers leaf values while keeping container hash mutable
{
    my $pkt = $hdr6 . pack_hashref(
        pack_short_bin('i') . chr(5),
        pack_short_bin('v') . chr(SRL_HDR_VARINT) . varint(200),
        pack_short_bin('s') . pack_short_bin('ro_leaf'),
        pack_short_bin('d') . chr(SRL_HDR_DOUBLE) . $native_double,
        pack_short_bin('u') . chr(SRL_HDR_UNDEF),
        pack_short_bin('cu') . chr(SRL_HDR_CANONICAL_UNDEF),
    );
    my $dec_ros = Sereal::Decoder->new( { set_readonly_scalars => 1 } );
    my $h       = $dec_ros->decode($pkt);
    ok( !Internals::SvREADONLY(%$h), 'set_readonly_scalars leaves hash itself mutable' );
    for my $k (qw(i v s d u cu)) {
        ok( Internals::SvREADONLY( $h->{$k} ), "set_readonly_scalars sets leaf '$k' readonly" );
    }
    $h->{extra} = 42;
    is( $h->{extra}, 42, 'mutable hash under set_readonly_scalars allows inserting new keys' );

    my $dec_ros_alias = Sereal::Decoder->new( {
        set_readonly_scalars => 1, alias_smallint => 1, alias_varint_under => 16,
        use_undef            => 1
    } );
    my $ha = $dec_ros_alias->decode($pkt);
    ok( !Internals::SvREADONLY(%$ha), 'set_readonly_scalars + aliases keeps hash mutable' );
    eval { $ha->{i} = 99; 1 };
    like(
        $@, qr/Modification of a read-only value/,
        'set_readonly_scalars + alias_smallint is readonly'
    );
    ok(
        exists $ha->{u} && !defined $ha->{u},
        'set_readonly_scalars + use_undef preserves undef key'
    );
}

# 8. UTF-8 hash keys and duplicate UTF-8 key detection under HV_FETCH_EMPTY_HE
{
    my $u8_bytes = "\xc3\xa9\xe2\x98\x83";    # UTF-8 for "\x{e9}\x{2603}"
    my $pkt_ok   = $hdr6 . pack_hashref(
        chr(SRL_HDR_STR_UTF8) . varint( length($u8_bytes) ) . $u8_bytes . chr(1),
        pack_short_bin('ascii') . chr(2),
    );
    my $dec     = Sereal::Decoder->new;
    my $decoded = $dec->decode($pkt_ok);
    is_deeply(
        $decoded, { "\x{e9}\x{2603}" => 1, ascii => 2 },
        'UTF-8 and ASCII hash keys round-trip'
    );
    my @u8k = grep { utf8::is_utf8($_) } keys %$decoded;
    is( scalar @u8k, 1, 'decoded UTF-8 hash key has UTF-8 flag set' );

    my $pkt_dup_u8 = $hdr6 . pack_hashref(
        chr(SRL_HDR_STR_UTF8) . varint( length($u8_bytes) ) . $u8_bytes . chr(1),
        chr(SRL_HDR_STR_UTF8) . varint( length($u8_bytes) ) . $u8_bytes . chr(2),
    );
    eval { $dec->decode($pkt_dup_u8); 1 };
    like( $@, qr/duplicate key/, 'duplicate UTF-8 hash key croaks cleanly' );

    # COPY of UTF-8 key triggers duplicate detection
    my $pkt_dup_copy_u8 =
          $hdr6
        . chr( SRL_HDR_HASHREF_LOW + 2 )
        . chr(SRL_HDR_STR_UTF8)
        . varint( length($u8_bytes) )
        . $u8_bytes
        . chr(1)
        . chr(SRL_HDR_COPY)
        . chr(2)
        . chr(2);
    eval { $dec->decode($pkt_dup_copy_u8); 1 };
    like( $@, qr/duplicate key/, 'COPY duplicate UTF-8 hash key croaks cleanly' );
}

# A leaf value that fails to decode must not leave a broken entry in a hash
# the caller can still reach through decode's output argument. The fast path
# once stored PL_sv_undef as a placeholder, so after the croak the key could
# not even be referenced ("Modification of non-creatable hash value").
{
    my $k1  = pack_short_bin('k1') . chr(1);
    my $k2  = pack_short_bin('k2');
    my %bad = (
        'string over max_string_length' => [
            { max_string_length => 10 },
            $k2 . pack_short_bin( 'x' x 20 )
        ],
        'truncated VARINT' => [ {}, $k2 . chr(SRL_HDR_VARINT) . "\x80\x80" ],
        'truncated DOUBLE' => [ {}, $k2 . chr(SRL_HDR_DOUBLE) . "\x00\x00" ],
    );
    for my $name ( sort keys %bad ) {
        my ( $opt, $tail ) = @{ $bad{$name} };
        my $pkt = $hdr6 . chr( SRL_HDR_HASHREF_LOW + 2 ) . $k1 . $tail;
        my $into;
        ok( !eval { Sereal::Decoder->new($opt)->decode( $pkt, $into ); 1 }, "$name croaks" );
        is( ref $into, 'HASH', "$name leaves the partial hash in the output argument" );
        my @broken = grep {
            !eval { my $r = \$into->{$_}; $into->{$_} = 'w'; 1 }
        } keys %$into;
        is( "@broken",   '',  "$name leaves every entry of the partial hash writable" );
        is( $into->{k1}, 'w', "$name keeps the entry decoded before the failure" );
    }

    # a duplicate key whose value is a leaf still croaks, without a leak of
    # the value read for it
    my $dup = $hdr6 . chr( SRL_HDR_HASHREF_LOW + 2 ) . $k1 . pack_short_bin('k1') . chr(2);
    eval { Sereal::Decoder->new->decode($dup); 1 };
    like( $@, qr/duplicate key/, 'duplicate key with a leaf value croaks' );
}

done_testing();
