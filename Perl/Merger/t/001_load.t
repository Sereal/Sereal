#!perl
use strict;
use warnings;
use Config;

use Test::More tests => 5;
use_ok('Sereal::Merger');
use_ok('Sereal::Merger::Constants');

ok(
    !eval {
        Sereal::Merger->new( { top_level_element => Sereal::Merger::SRL_TOP_LEVEL_HASH() } ); 1;
    },
    "top-level hash output is rejected at construction"
);
like(
    $@, qr/does not support top-level hash output/,
    "error identifies the unsupported container"
);

SKIP: {
    skip 'requires UV wider than 32 bits', 1 if $Config{uvsize} <= 4;
    ok(
        !eval { Sereal::Merger->new( { protocol_version => 4294967297 } ); 1 },
        "a protocol version outside the wire range cannot wrap to v1"
    );
}
