use 5.014;
use strict;
use warnings;

use Config;
use Cwd qw(abs_path);
use ExtUtils::CBuilder;
use File::Copy qw(copy);
use File::Spec;
use File::Temp qw(tempdir);
use FindBin;
use Test::More;

my $root = abs_path( shift || "$FindBin::Bin/.." );
die "Unexpected arguments: @ARGV\n" if @ARGV;
my $work    = tempdir( 'sereal-csnappy-XXXXXXXX', TMPDIR => 1, CLEANUP => 1 );
my $builder = ExtUtils::CBuilder->new( quiet => 1 );
plan skip_all => 'C compiler unavailable' unless $builder->have_compiler;

for my $variant (qw(native strict_alignment)) {
    my $source = File::Spec->catfile( $work, "$variant.c" );
    copy( "$FindBin::Bin/csnappy_regression.c", $source ) or die "copy: $!";
    my $flags  = $variant eq 'strict_alignment' ? '-DSEREAL_CSNAPPY_TEST_STRICT_ALIGNMENT=1' : '';
    my $object = eval {
        $builder->compile(
            source               => $source, include_dirs => ["$root/shared/snappy"],
            extra_compiler_flags => $flags
        );
    };
    ok( defined $object, "$variant regression compiles" ) or do { diag($@); next };
    my $executable = eval { $builder->link_executable( objects => $object ) };
    ok( defined $executable, "$variant regression links" ) or do { diag($@); next };
    my $status = system {$executable} $executable;
    is( $status, 0, "$variant literal comparison and round trips" );
}
done_testing();
