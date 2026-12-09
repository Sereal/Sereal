#!perl

use strict;
use warnings;

use File::Spec;
use lib File::Spec->catdir(qw(t lib));
use Sereal::TestSet qw(have_encoder_and_decoder Header);
use Sereal::Decoder qw(sereal_decode_with_object scalar_looks_like_sereal);
use Test::More;
use Data::Dumper;
use B ();
use Config;

my $srl_decoder           = Sereal::Decoder->new();
my $empty_array_as_sereal = "=\363rl\4\0\@";

my $dec = sereal_decode_with_object( $srl_decoder, $empty_array_as_sereal );
is( Dumper($dec), Dumper( [] ), "check that sereal_decode_with_object works as expected" );
is(
    scalar_looks_like_sereal($empty_array_as_sereal), 4,    #expect version 4
    "check that scalar_looks_like_sereal works as expected"
);

# The decoder as an anonymous temporary: the custom op used to leave
# srl_begin_decoding()'s savestack destructor registered on the caller's scope,
# by which point FREETMPS had already freed the struct. See
# t/905_regr_savestack_scope.t.
{
    my $tmp = sereal_decode_with_object( Sereal::Decoder->new, $empty_array_as_sereal );
    is( Dumper($tmp), Dumper( [] ), "sereal_decode_with_object works with a temporary decoder" );
}
{
    my $d = Sereal::Decoder->new;
    sereal_decode_with_object( $d, $empty_array_as_sereal );
    is_deeply(
        [ $d->flag_names_volatile ], [],
        "the custom op leaves no cleanup hook pending on the caller's scope"
    );
}

pass("did not segfault!");

{
    my @warnings;
    local $SIG{__WARN__} = sub { push @warnings, @_ };
    my @versions = ( 'before', scalar_looks_like_sereal( $empty_array_as_sereal . '' ), 'after' );
    is_deeply( \@versions, [ 'before', 4, 'after' ], 'inspection preserves adjacent stack values' );
    scalar_looks_like_sereal( $empty_array_as_sereal . '' );

    my $packet = Header( 4, "\x07" ) . "\x40";
    for my $suffix (
        '', '_only_header', '_with_header', '_with_offset',
        '_only_header_with_offset', '_with_header_and_offset'
        )
    {
        my $body     = $suffix !~ /only_header/;
        my $header   = $suffix =~ /header/;
        my $offset   = $suffix =~ /offset/;
        my $expected = $header ? ( $body ? [ 7, [] ] : 7 ) : [];
        for my $outputs ( 0 .. ( $body + $header ) ) {
            my @expressions = ( '$_[0]', '$_[1]' );
            push @expressions, '$_[2]' if $offset;
            push @expressions, '$_[3]' if $outputs;
            push @expressions, '$_[4]' if $outputs == 2;
            my $name = "sereal_decode${suffix}_with_object";
            my $probe =
                eval 'sub { Sereal::Decoder::' . $name . '(' . join( ', ', @expressions ) . ') }';
            die $@ unless $probe;
            my @args   = ( $srl_decoder, $offset ? 'prefix' . $packet : $packet, 6, undef, undef );
            my $label  = "$name with $outputs output arguments";
            my $result = $probe->(@args);
            is_deeply( $result, $expected, "$label in scalar context" );
            my @results = ( 'before', $probe->(@args), 'after' );
            is_deeply( \@results, [ 'before', $expected, 'after' ], "$label in list context" );
            $probe->(@args);
            is_deeply( $args[3], $body ? [] : 7, "$label fills the first output in void context" )
                if $outputs;
            is( $args[4], 7, "$label fills the header output in void context" )
                if $outputs == 2;
        }
    }
    is_deeply( \@warnings, [], 'custom ops balance stack references without warnings' );
}

sub custom_op_metadata {
    my ($code) = @_;
    my @pending = ( B::svref_2object($code)->ROOT );
    my %metadata;
    while ( my $op = pop @pending ) {
        next unless $$op;
        my $name = $op->name;
        $metadata{$name} = $op->desc
            if $name =~
            /\A(?:sereal_|scalar_looks_like_sereal|get_sereal_checksum|validate_sereal_checksum)/;
        push @pending, $op->sibling;
        push @pending, $op->first if $op->can('first');
    }
    return \%metadata;
}

my $decoder_probe = eval q{sub {
    Sereal::Decoder::sereal_decode_with_object($_[0], $_[1]);
    Sereal::Decoder::scalar_looks_like_sereal($_[1]);
    Sereal::Decoder::get_sereal_checksum($_[1]);
    Sereal::Decoder::validate_sereal_checksum($_[1]);
}};
die $@ unless $decoder_probe;
my %expected_decoder = map { $_ => $_ } qw(
    sereal_decode_with_object scalar_looks_like_sereal
    get_sereal_checksum validate_sereal_checksum
);
my $have_custom_ops = $] >= 5.014;

SKIP: {
    skip 'custom ops are unavailable on this Perl', 1 unless $have_custom_ops;
    is_deeply(
        custom_op_metadata($decoder_probe), \%expected_decoder,
        'all four decoder custom ops keep distinct names and descriptions'
    );
}

my $encoder_probe;
if ( have_encoder_and_decoder() && $Sereal::Encoder::VERSION >= 3.0 ) {
    $encoder_probe = eval q{sub { Sereal::Encoder::sereal_encode_with_object($_[0], $_[1]) }};
    die $@ unless $encoder_probe;
}
my $expected_encoder = { sereal_encode_with_object => 'sereal_encode_with_object' };
SKIP: {
    skip 'encoder custom op is unavailable', 1 unless $encoder_probe && $have_custom_ops;
    is_deeply(
        custom_op_metadata($encoder_probe), $expected_encoder,
        'encoder custom op keeps its name and description'
    );
}

SKIP: {
    skip 'threaded custom ops are unavailable', 5 unless $Config{useithreads} && $have_custom_ops;
    require threads;
    my $result = threads->create(
        sub {
            my $decoder = Sereal::Decoder->new;
            return [
                custom_op_metadata($decoder_probe),
                $encoder_probe ? custom_op_metadata($encoder_probe) : undef,
                sereal_decode_with_object( $decoder, $empty_array_as_sereal ),
                scalar_looks_like_sereal($empty_array_as_sereal),
            ];
        } )->join;
    is_deeply( $result->[0], \%expected_decoder, 'cloned decoder custom-op metadata works' );
    SKIP: {
        skip 'encoder is unavailable', 1 unless $encoder_probe;
        is_deeply( $result->[1], $expected_encoder, 'cloned encoder custom-op metadata works' );
    }
    is_deeply( $result->[2], [], 'custom-op decoding works in the child interpreter' );
    is( $result->[3], 4, 'custom-op inspection works in the child interpreter' );
    is_deeply(
        custom_op_metadata($decoder_probe), \%expected_decoder,
        'parent metadata survives child interpreter destruction'
    );
}

done_testing();
