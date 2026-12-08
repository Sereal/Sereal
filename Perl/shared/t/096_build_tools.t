#!perl
use strict; use warnings;
use lib '.', 'inc';
use Test::More;

BEGIN {
    plan skip_all => 'Build helpers are not shipped with this distribution'
        unless -f 'inc/Sereal/BuildTools.pm' && -f 'inc/Devel/CheckLib.pm';
}

# Devel::CheckLib looks for a C compiler as it loads, and dies if none
# is on PATH, as in a test run outside the build environment. The test
# replaces its probe, so it needs no compiler, only the module.
BEGIN {
    if ( !eval { require Devel::CheckLib; Devel::CheckLib->import; 1 } ) {
        my ($why) = split /\n/, $@;    # a skip reason must fit on one line
        plan skip_all => "Devel::CheckLib cannot load: $why";
    }
}
use inc::Sereal::BuildTools;

# A Perl core build skips this probe, so test it as a CPAN build runs it.
delete $ENV{PERL_CORE};

for my $supported ( 0, 1 ) {
    no warnings 'redefine';
    local *inc::Sereal::BuildTools::Config = { %Config::Config, gccversion => 'Clang 10.0.0' };
    my $calls = 0;
    local *Devel::CheckLib::check_lib = sub {
        my %args = @_;
        like(
            $args{ccflags}, qr/-Werror=unknown-warning-option/,
            'unknown warning is fatal in probe'
        );
        ok( $args{not_execute}, 'probe does not run a target executable' );
        ++$calls;
        return $supported;
    };
    my $flags = inc::Sereal::BuildTools::build_optimize();
    is( $calls, 1, 'Clang warning support checked once' );
    is(
        !!( $flags =~ /-Wno-compound-token-split-by-macro/ ), !!$supported,
        'suppression added only if supported'
    );
}
done_testing;
