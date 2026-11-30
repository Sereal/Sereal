use 5.014;

use strict;
use warnings;
use Cwd qw(getcwd);

my $shared_dir     = "../../shared";
my $in_source_repo = -e "../../../.git" && -d $shared_dir;
unshift @INC, "..",        "../inc";
unshift @INC, $shared_dir, "$shared_dir/inc" if $in_source_repo;

require inc::Sereal::BuildTools;
inc::Sereal::BuildTools::link_files( $shared_dir, 'bare_minimum' ) if $in_source_repo;

if ($in_source_repo) {
    foreach (qw/srl_iterator.h/) {
        -l $_ && unlink($_);
        symlink( "../Iterator/$_", $_ ) or warn $!;
    }
}

# A direct build from Tie/ still needs Iterator's generated source links
# and Makefile before its own compilation can start in parallel. Path's
# Makefile.PL configures Iterator into Path's blib first; a later direct
# Tie build must retarget Iterator to Tie's blib, or Tie's tests cannot
# load Sereal::Path::Iterator.
sub iterator_targets_tie {
    open my $fh, '<', '../Iterator/Makefile' or return 0;
    while (<$fh>) {
        return 1 if m{^INST_LIB\s*=\s*\.\./Tie/blib/lib\s*$};
    }
    return 0;
}

my $configured_by_path = do { no warnings 'once'; @ExtUtils::MakeMaker::Parent };
if ( $configured_by_path ? !-f '../Iterator/Makefile' : !iterator_targets_tie() ) {
    my $directory = getcwd();
    chdir '../Iterator' or die "Cannot enter Iterator: $!";
    my $status = system( $^X, 'Makefile.PL',
        'INST_LIB=../Tie/blib/lib', 'INST_ARCHLIB=../Tie/blib/arch'
    );
    chdir $directory or die "Cannot return to Tie: $!";
    die "Iterator configuration failed (status $status)\n" if $status;
}

my $libs    = '';
my $subdirs = [];
my $objects =
    '$(BASEEXT)$(OBJ_EXT) ../Iterator/srl_iterator$(OBJ_EXT) ../Iterator/srl_decoder$(OBJ_EXT)';
my $defines = inc::Sereal::BuildTools::build_defines();

# Prefer external libraries over the ones bundled in ../Iterator/.
inc::Sereal::BuildTools::check_external_libraries_from_dir(
    \$libs, \$defines, \$objects,
    '../Iterator'
);

# See lib/ExtUtils/MakeMaker.pm for details of how to influence
# the contents of the Makefile that is written.
inc::Sereal::BuildTools::WriteMakefile(
    MIN_PERL_VERSION => '5.014',
    META_MERGE       => {
        resources => {
            repository => {
                url => 'git://github.com/Sereal/Sereal.git',
            },
            bugtracker => {
                web => 'https://github.com/Sereal/Sereal/issues',
            },
        },
        'meta-spec' => { version => 2 },
    },
    TEST_REQUIRES => {
        'Test::More'        => 0.98,
        'Test::Deep'        => 0,
        'Test::Exception'   => 0.38,
        'Test::Differences' => 0,
        'Scalar::Util'      => 0,
        'Data::Dumper'      => 0,
        'Sereal::Encoder'   => '7.009',
        'Sereal::Decoder'   => '7.009',
    },
    BUILD_REQUIRES => {
        'File::Find'        => 0,
        'File::Path'        => 0,
        'ExtUtils::ParseXS' => '2.21',
    },
    CONFIGURE_REQUIRES => {
        'ExtUtils::MakeMaker' => '7.0',
    },
    NAME          => 'Sereal::Path::Tie',
    VERSION_FROM  => 'lib/Sereal/Path/Tie.pm',                    # finds $VERSION
    PREREQ_PM     => { 'XSLoader' => 0 },
    LICENSE       => 'perl',
    ABSTRACT_FROM => 'lib/Sereal/Path/Tie.pm',
    AUTHOR        => 'Ivan Kruglov <ivan.kruglov@yahoo.com>',
    LIBS          => [$libs],                                     # e.g., '-lm'
    DEFINE        => $defines,
    INC           => '-I.',                                       # e.g., '-I. -I/usr/include/other'
    OPTIMIZE      => inc::Sereal::BuildTools::build_optimize(),
    OBJECT        => $objects,
    depend        => {
        '$(BASEEXT)$(OBJ_EXT)' => join(' ', glob('*.h')),
    },
    test          => { TESTS => "t/*.t t/*/*/*.t" },
    DIR           => $subdirs,
);
