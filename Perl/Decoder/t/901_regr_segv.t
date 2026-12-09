#!perl
use strict;
use warnings;
use Test::More;
use File::Spec;
use lib File::Spec->catdir(qw(t lib));

BEGIN {
    lib->import('lib')
        if !-d 't';
}

use Sereal::TestSet;
use Sereal::Decoder;
use Test2::Tools::Warnings qw(warnings);

SCOPE: {
    my $d = Sereal::Decoder->new;
    is_deeply(
        warnings {
            eval { $d->decode("=srl\1\0\321j\3\3\3\3\3\3\3\3\3\3.\1") }
        },
        [],
        "no warnings"
    );
    is_deeply(
        warnings {
            eval { $d->decode("=srl\1\0\254/\6") }
        },
        [],
        "no warnings"
    );
}

pass("Alive");

done_testing();
