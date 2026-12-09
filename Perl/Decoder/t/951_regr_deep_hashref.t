use strict;
use Test::More;

# Native Windows and Cygwin use an executable-defined main thread stack,
# which may be too small for the 9999-level case. On Windows the default
# limit is lowered to fit the stack, so that test still runs.
plan tests => 2;

use Sereal::Decoder;

SKIP: {
    skip "$^O main thread stack may be too small for 9999 hashes", 1
        if $^O eq 'cygwin' || $^O eq 'MSWin32';

    # { k => { k => ... } }, 9999 hashes deep: within an explicit 10000 limit.
    my $doc   = "=\xF3rl\x03\x00" . ( "\x51\x61k" x 9999 ) . "\x00";
    my $data  = Sereal::Decoder->new( { max_recursion_depth => 10000 } )->decode($doc);
    my $depth = 0;
    ( $data, $depth ) = ( $data->{k}, $depth + 1 ) while ref $data;
    is( $depth, 9999, "9999 nested hashes decode" );
}

my $default_limit = $^O eq 'cygwin' ? 4096 : 8192;
eval {
    Sereal::Decoder->new->decode( "=\xF3rl\x03\x00" . ( "\x51\x61k" x $default_limit ) . "\x00" );
};
if ( $^O eq 'MSWin32' ) {

    # Windows lowers the default to what the thread's stack can hold.
    my ($limit) = $@ =~ /Reached recursion limit \((\d+)\)/;
    ok( $limit && $limit <= $default_limit, "default limit rejects $default_limit levels" )
        or diag($@);
}
else {
    like(
        $@, qr/Reached recursion limit \($default_limit\)/,
        "default limit rejects $default_limit levels"
    );
}
