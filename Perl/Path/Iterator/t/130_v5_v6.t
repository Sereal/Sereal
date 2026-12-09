#!perl
use strict;
use warnings;

use Config;
use Test::More;
use Sereal::Path::Iterator;
use Sereal::Encoder;

my $key = "0123456789abcdef";

# hand-built documents: protocol v6 header without a suffix, then the body
sub v6_doc       { return "=\xF3rl\x06\x00" . join( '', @_ ) }
sub arrayref     { my $n = shift; return chr( 0x40 + $n ) }
sub short_binary { my $s = shift; return chr( 0x60 + length $s ) . $s }

sub warnings_of {
    my ($code) = @_;
    my @warnings;
    local $SIG{__WARN__} = sub { push @warnings, $_[0] };
    $code->();
    return @warnings;
}

subtest "NO and YES tags (protocol v5)" => sub {
    plan skip_all => "perl $] has no distinct booleans" if $] < 5.036;
    my $spi = Sereal::Path::Iterator->new( Sereal::Encoder->new->encode( [ !!1, !!0, "after" ] ) );
    $spi->step_in();
    is( $spi->decode(), !!1, 'decode YES' );
    is_deeply( [ $spi->info() ], [ SRL_INFO_SCALAR, 1 ], 'info of YES' );
    $spi->next(2);
    is( $spi->decode(), 'after', 'step over YES and NO' );
};

subtest "decode() knows the document's protocol version" => sub {
    my $spi = Sereal::Path::Iterator->new( Sereal::Encoder->new->encode( [ -100, v1.2.3 ] ) );
    $spi->step_in();
    is( $spi->decode(), -100, 'decode NEG_VARINT (protocol v6)' );
    $spi->next();
    is( sprintf( '%vd', $spi->decode() ), '1.2.3', 'decode a v-string (protocol v6 EXTEND)' );
};

subtest "v7 portable floats and declarations" => sub {
    my $doc = Sereal::Encoder->new( { protocol_version => 7 } )->encode( [ 0.5, 0.1, 'after' ] );
    my $spi = Sereal::Path::Iterator->new($doc);
    $spi->step_in();
    is( $spi->decode(), 0.5, 'decode v7 FLOAT' );
    $spi->next();
    is( $spi->decode(), 0.1, 'decode v7 DOUBLE' );
    $spi->next();
    is( $spi->decode(), 'after', 'step over v7 DOUBLE' );

    my $bad_declaration = "=\xF3rl\x07\x00\x3e\x01\x01\x7f\x01";
    ok(
        !eval { Sereal::Path::Iterator->new($bad_declaration); 1 },
        'unknown declaration is rejected'
    );
    like( $@, qr/Unknown declaration kind/, 'declaration error identifies the problem' );
};

subtest "v7 LONG_DOUBLE uses its declaration during partial decode" => sub {
    plan skip_all => 'requires a little-endian x87 long double ABI'
        unless $Config{archname} =~ /(?:x86_64|i[3-6]86)/
        && $Config{byteorder} =~ /^1234/
        && ( $Config{longdblsize} == 12 || $Config{longdblsize} == 16 );
    my $native = ( "\0" x 7 ) . "\x80\xfe\x3f" . ( "\0" x ( $Config{longdblsize} - 10 ) );
    my $doc =
          "=\xF3rl\x07\x00\x3e\x01\x03\x01\x02"
        . chr( $Config{longdblsize} )
        . "\x42\x24"
        . $native
        . short_binary('after');
    my $spi = Sereal::Path::Iterator->new($doc);
    $spi->step_in();
    is( $spi->decode(), 0.5, 'decode declared LONG_DOUBLE' );
    $spi->next();
    is( $spi->decode(), 'after', 'step over declared LONG_DOUBLE' );
    $spi->set( "=\xF3rl\x07\x00\x41\x24" . $native );
    $spi->step_in;
    ok( !eval { $spi->decode; 1 }, 'replacement cannot inherit a previous declaration' );
    like( $@, qr/LONG_DOUBLE requires a declaration/, 'new declaration state is used' );
};

subtest "UNDEF_DEADLY is an ordinary undef" => sub {
    for my $tag ( "\x3e\xff", "\xbe\xff" ) {
        my $spi = Sereal::Path::Iterator->new( v6_doc( arrayref(2), $tag, short_binary("after") ) );
        $spi->step_in();
        is_deeply( [ $spi->info() ], [ SRL_INFO_SCALAR, 1 ], 'info identifies a scalar' );
        ok( !defined $spi->decode(), 'decode returns undef' );
        $spi->next();
        is( $spi->decode(), 'after', 'skip consumes both bytes and no payload' );
    }
    my $spi =
        Sereal::Path::Iterator->new( v6_doc( arrayref(2), "\x3e\x00", short_binary("after") ) );
    $spi->step_in();
    ok( !eval { $spi->next(); 1 }, 'extension ID 0 remains unassigned' );
    like( $@, qr/Unknown extended tag ID 0/, 'unassigned extension is rejected' );
};

subtest "FLOAT_128 (protocol v5)" => sub {
    my $spi = Sereal::Path::Iterator->new(
        v6_doc( arrayref(2), chr(56), "\x11" x 16, short_binary("z") ) );
    $spi->step_in();
    is_deeply( [ $spi->info() ], [ SRL_INFO_SCALAR, 1 ], 'info of FLOAT_128' );
    $spi->next();
    is( $spi->decode(), 'z', 'step over FLOAT_128' );
};

subtest "LONG_DOUBLE is sizeof(long double) like the decoder" => sub {
    my $spi = Sereal::Path::Iterator->new(
        v6_doc( arrayref(2), chr(36), "\x00" x $Config{longdblsize}, short_binary("z") ) );
    $spi->step_in();
    $spi->next();
    is( $spi->decode(), 'z', "step over a $Config{longdblsize} byte LONG_DOUBLE" );
};

subtest "PAD before a value" => sub {
    my $spi = Sereal::Path::Iterator->new(
        v6_doc( arrayref(2), chr(63) x 2, short_binary("a"), short_binary("b") ) );
    $spi->step_in();
    $spi->next();
    is( $spi->decode(), 'b', 'next() steps over PAD and the padded value' );

    $spi = Sereal::Path::Iterator->new(
        v6_doc( arrayref(2), short_binary("a"), chr(63), short_binary("b") ) );
    $spi->step_in(2);
    is( $spi->decode(), 'b', 'step_in() steps over PAD' );
};

subtest "truncated payloads" => sub {
    for my $tag ( 34, 35, 36, 56 ) {
        my $spi = Sereal::Path::Iterator->new( v6_doc( arrayref(2), chr($tag), "\x00\x00" ) );
        $spi->step_in();
        ok( !eval { $spi->next(); 1 }, "truncated payload of tag $tag is rejected" );
        like( $@, qr/Unexpected termination of packet/, 'with a bounds error' );
    }
};

subtest "checksummed documents (protocol v6)" => sub {
    my $doc = Sereal::Encoder->new( { checksum_key_v3 => $key } )->encode( [ 'a', { b => 2 } ] );

    my $spi =
        Sereal::Path::Iterator->new( $doc, { checksum_key_v3 => $key, checksum_policy => 'die' } );
    $spi->step_in();
    $spi->next();
    is_deeply( $spi->decode(), { b => 2 }, 'verified and iterated' );

    my $tampered = $doc;
    substr( $tampered, -1, 1 ) ^= "\x01";
    ok(
        !eval {
            Sereal::Path::Iterator->new(
                $tampered,
                { checksum_key_v3 => $key, checksum_policy => 'die' } ); 1;
        },
        'tampered document is rejected'
    );
    like( $@, qr/checksum verification failed/, 'with the checksum error' );
    ok( !eval { $spi->set($tampered); 1 }, 'failed authentication rejects replacement' );
    is_deeply(
        $spi->decode, { b => 2 },
        'verified document and position survive failed replacement'
    );
    $doc = $tampered;
    is_deeply( $spi->decode, { b => 2 }, 'verified snapshot survives alteration of input scalar' );
    $doc = Sereal::Encoder->new( { checksum_key_v3 => $key } )->encode( [ 'a', { b => 2 } ] );

    my @warnings = warnings_of(
        sub {
            local $Sereal::DefaultKey;
            $spi = Sereal::Path::Iterator->new($doc);
        } );
    $spi->step_in();
    is( $spi->decode(), 'a', 'iterated without a key under the default policy' );
    like( "@warnings", qr/without authentication/, 'and warned about it' );

    my $sp = Sereal::Path->new( $doc, { checksum_key_v3 => $key, checksum_policy => 'die' } );
    is( $sp->value('$[1].b'), 2, 'Sereal::Path passes the checksum options on' );

    my $generic_doc = Sereal::Encoder->new( { checksum_key => $key, checksum_mode => 'v3' } )
        ->encode( ['generic key and mode'] );
    $spi = Sereal::Path::Iterator->new(
        $generic_doc, {
            checksum_key => $key, checksum_mode => 'none', checksum_policy => 'require_v2',
        } );
    $spi->step_in();
    is(
        $spi->decode(), 'generic key and mode',
        'reader uses document mode and honors the minimum policy'
    );
    my $weaker = Sereal::Encoder->new( { checksum_key_v1 => $key } )->encode( ['weaker'] );
    ok(
        !eval {
            Sereal::Path::Iterator->new(
                $weaker, {
                    checksum_key => $key, checksum_policy => 'require_v2',
                } ); 1;
        },
        'reader rejects a checksum below its minimum'
    );
    like(
        $@, qr/requires checksum mode v2 or higher/,
        'minimum error identifies the required level'
    );
    }
    if eval { require Sereal::Path; 1 };

done_testing();
