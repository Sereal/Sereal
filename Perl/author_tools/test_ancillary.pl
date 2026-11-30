#!/usr/bin/env perl
use 5.014;
use strict;
use warnings;

use Archive::Tar ();
use Config;
use Cwd            qw(abs_path getcwd);
use File::Basename qw(dirname);
use File::Path     ();
use File::Spec;
use File::Temp       qw(tempdir);
use Getopt::Long     qw(GetOptions);
use Text::ParseWords qw(shellwords);

my $jobs = 8;
my $report;
GetOptions( 'jobs=i' => \$jobs, 'report=s' => \$report )
    or die "Usage: $0 [--jobs N] [--report FILE]\n";
die "jobs must be positive\n" unless $jobs > 0;
die "Unexpected arguments: @ARGV\n" if @ARGV;

my $root      = abs_path( dirname(__FILE__) . '/..' );
my @make      = shellwords( $Config{make} );
my $workspace = tempdir( 'sereal-ancillary-XXXXXXXX', TMPDIR => 1, CLEANUP => 1 );
my $original  = getcwd();
$report = File::Spec->rel2abs( $report, $original ) if defined $report;
END { chdir $original if defined $original && -d $original }
local $ENV{SEREAL_USE_BUNDLED_LIBS} = 1;
local $ENV{PERL_MM_USE_DEFAULT}     = 1;
local $ENV{PERL5OPT};

# Never inherit another checkout's blibs or an incompatible Perl's modules.
my @core = map { ( "$root/$_/blib/lib", "$root/$_/blib/arch" ) } qw(Decoder Encoder);
local $ENV{PERL5LIB} = join( $Config{path_sep}, @core );
run(
    $^X, '-e', '
    use Cwd qw(abs_path);
    use Sereal::Encoder 7.009 ();
    use Sereal::Decoder 7.009 ();
    my $root = shift;
    for my $module (qw(Encoder Decoder)) {
        my $path = "Sereal/$module.pm";
        die "Expected local $module blib, loaded $INC{$path}\n"
            unless abs_path($INC{$path}) eq abs_path("$root/$module/blib/lib/$path");
    }
', $root
);

for my $distribution (qw(Path Merger Splitter)) {
    my $source = "$root/$distribution";
    chdir $source or die "Cannot enter $source: $!";
    run( $^X, 'Makefile.PL' );
    build_and_test();

    open my $makefile, '<', 'Makefile' or die "Cannot read Makefile: $!";
    my ($distname) = map { /^DISTVNAME\s*=\s*(\S+)/ ? $1 : () } <$makefile>;
    close $makefile or die "Cannot close Makefile: $!";
    die "Cannot find DISTVNAME in Makefile\n" unless defined $distname;
    unlink "$distname.tar.gz" or die "Cannot replace $distname.tar.gz: $!"
        if -e "$distname.tar.gz";
    run( @make, 'dist' );
    my $archive = abs_path("$distname.tar.gz");
    die "Missing $distname.tar.gz\n" unless defined $archive && -f $archive;
    chdir $workspace                             or die "Cannot enter $workspace: $!";
    Archive::Tar->extract_archive( $archive, 1 ) or die "Cannot extract $archive\n";

    if ( $distribution eq 'Path' ) {

        # Test Tie before parent configuration can provide a shared blib.
        chdir "$distname/Tie" or die "Cannot enter standalone Tie: $!";
        run( $^X, 'Makefile.PL' );
        build_and_test();

        # Reconfiguring standalone must refresh Iterator's build settings.
        {
            local $ENV{DEBUG} = 5;
            run( $^X, 'Makefile.PL' );
            for my $file ( 'Makefile', '../Iterator/Makefile' ) {
                open my $fh, '<', $file or die "Cannot read $file: $!";
                my ($defines) = grep { /^DEFINE\s*=/ } <$fh>;
                close $fh or die "Cannot close $file: $!";
                die "$file did not adopt DEBUG=5\n"
                    unless defined $defines && $defines =~ /(?:^|\s)-DDEBUG=5(?:\s|$)/;
            }
        }

        # A matching Perl-module destination can conceal a stale XS path.
        chdir '../Iterator' or die "Cannot enter Iterator: $!";
        run( $^X, 'Makefile.PL', 'INST_LIB=../Tie/blib/lib', 'INST_ARCHLIB=blib/arch' );
        chdir '../Tie' or die "Cannot return to Tie: $!";
        File::Path::remove_tree('blib');
        run( $^X, 'Makefile.PL' );
        build_and_test();
        my $iterator_xs = "blib/arch/auto/Sereal/Path/Iterator/Iterator.$Config{dlext}";
        die "Iterator XS library was not installed into Tie's blib: $iterator_xs\n"
            unless -f $iterator_xs;
        chdir $workspace or die "Cannot return to $workspace: $!";

        # A second extraction gives the parent a genuinely clean build.
        File::Path::remove_tree($distname);
        Archive::Tar->extract_archive( $archive, 1 ) or die "Cannot extract $archive\n";
    }
    chdir $distname or die "Cannot enter $distname: $!";
    die "Packaged build is still in source-repository mode\n"
        if -e '../this_is_the_Sereal_repo.txt';
    run( $^X, 'Makefile.PL' );
    build_and_test();

    # Exercise incremental recursion as well as the first parallel build.
    run( @make, "-j$jobs" );

    if ( $distribution eq 'Path' ) {

        # A direct Tie build after the parent's must retarget Iterator.
        chdir 'Tie' or die "Cannot enter Tie after the parent build: $!";
        run( $^X, 'Makefile.PL' );
        build_and_test();
    }
}

chdir $original or die "Cannot return to $original: $!";
my @includes = map { ( "-I$root/$_/blib/lib", "-I$root/$_/blib/arch" ) } qw(Path Merger Splitter);
run(
    $^X, @includes, "$root/author_tools/test_ancillary_corpus.pl",
    defined($report) ? ( '--report', $report ) : () );
print "Ancillary source, packaged and corpus checks passed with $^X\n";

sub build_and_test {
    run( @make, "-j$jobs" );
    run( @make, 'test' );
}

sub run {
    my @command = @_;
    print "\n", getcwd(), ': ', join( ' ', @command ), "\n";
    system { $command[0] } @command;
    die "Command failed (status $?): @command\n" if $?;
}
