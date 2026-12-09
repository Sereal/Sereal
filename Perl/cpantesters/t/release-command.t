use 5.014;
use strict;
use warnings;
use Test::More;
use Cwd            qw(getcwd abs_path);
use File::Path     qw(make_path);
use File::Temp     qw(tempdir);
use File::Basename qw(dirname);
use FindBin;

my $script = abs_path("$FindBin::Bin/../../fixver.pl");
my $dir    = tempdir( CLEANUP => 1 );
my $cwd    = getcwd();
my @files  = qw(
    Decoder/lib/Sereal/Decoder.pm Encoder/lib/Sereal/Encoder.pm
    Decoder/lib/Sereal/Decoder/Constants.pm Encoder/lib/Sereal/Encoder/Constants.pm
    Encoder/Makefile.PL Sereal/lib/Sereal.pm Sereal/Makefile.PL
    Decoder/Changes Encoder/Changes Sereal/Changes
    Path/lib/Sereal/Path.pm Path/lib/Sereal/Path/Constants.pm
    Path/Iterator/lib/Sereal/Path/Iterator.pm Path/Tie/lib/Sereal/Path/Tie.pm
    Merger/lib/Sereal/Merger.pm Merger/lib/Sereal/Merger/Constants.pm
    Splitter/lib/Sereal/Splitter.pm Splitter/lib/Sereal/Splitter/Constants.pm
    Path/Makefile.PL Merger/Makefile.PL Splitter/Makefile.PL
    Path/Changes Merger/Changes Splitter/Changes
);

# Version files get a $VERSION, the ancillary Makefile.PLs the Encoder and
# Decoder versions their tests require.
sub fixture {
    my ($file) = @_;
    return "    'Sereal::Encoder' => '7.008',\n    'Sereal::Decoder' => '7.008',\n"
        if $file =~ m{^(?:Path|Merger|Splitter)/Makefile\.PL$};
    return "our \$VERSION = '7.008';\n";
}

for my $file (@files) {
    make_path( dirname("$dir/$file") );
    open my $fh, '>', "$dir/$file" or die $!;
    print {$fh} $file =~ /Changes$/
        ? "Unreleased\n    * Portable test fixes\n\n7.008\n    * Prior release\n"
        : fixture($file);
    close $fh or die $!;
}
chdir $dir or die $!;
open my $fh, '-|', $^X, $script, '7.009', 'test release checks' or die $!;
my $commands = do { local $/; <$fh> };
ok( close($fh), 'generate release commands in an isolated fixture' );
chdir $cwd or die $!;
like(
    $commands,
    qr{perl cpantesters/fetch-reports\.pl --version '7\.008' --check &&\s*\./clean_regen_and_tidy &&\s*\./clean_make_all &&\s*perl author_tools/test_ancillary\.pl [^\n]+&&\s*perl author_tools/encoder_compat_matrix\.pl &&\s*git-compose-commit}s,
    'report review and regeneration precede the build, ancillary and compatibility checks, and release commit'
);
for my $dist (qw(Path Merger Splitter)) {
    like( $commands, qr/^git tag Sereal-$dist-7\.009 /m, "tag $dist with the core release" );
    like(
        $commands, qr{^cpan-upload-http [^\n]* $dist/Sereal-$dist-7\.009\.tar\.gz\b}m,
        "upload $dist with the core release"
    );
    open my $makefile, '<', "$dir/$dist/Makefile.PL" or die $!;
    my $prereqs = do { local $/; <$makefile> };
    my $bumped  = () = $prereqs =~ /'Sereal::(?:En|De)coder' => '7\.009'/g;
    is( $bumped, 2, "$dist tests require the matching Encoder and Decoder" );
}
like( $commands, qr/Release v7\.009/, 'release subject remains intact' );
like(
    $commands,
    qr{git-compose-commit[^\n]+&&\s*git push &&\s*perl author_tools/check_release_ci\.pl &&\s*git tag}s,
    'push release commit and require exact-commit CI before creating release tags'
);
open my $changed, '<', "$dir/Decoder/Changes" or die $!;
my $notes = do { local $/; <$changed> };
like(
    $notes, qr/^7\.009\n    \* test release checks\n    \* Portable test fixes/m,
    'promote unreleased notes into the new release'
);
unlike( $notes, qr/^Unreleased$/m, 'do not leave release fixes under an unreleased heading' );

open my $bad, '>', "$dir/Encoder/Changes" or die $!;
print {$bad} "7.007\n    * Different history\n";
close $bad or die $!;
chdir $dir or die $!;
open my $failed, '-|', $^X, $script, '7.009', 'test mismatched histories' or die $!;
{ local $/; my $ignored = <$failed> }
ok( !close($failed), 'mismatched distribution histories block release preparation' );
chdir $cwd or die $!;
open my $unchanged, '<', "$dir/Decoder/Changes" or die $!;
is( do { local $/; <$unchanged> }, $notes, 'failed preparation leaves other changelogs unchanged' );

my $skipped = tempdir( CLEANUP => 1 );
for my $file (@files) {
    make_path( dirname("$skipped/$file") );
    open my $fh, '>', "$skipped/$file" or die $!;
    print {$fh} $file =~ /Changes$/
        ? "Unreleased\n    * Fixes\n\n7.009\n    * Not released.\n\n7.008\n    * Prior release\n"
        : fixture($file);
    close $fh or die $!;
}
chdir $skipped or die $!;
open my $skip, '-|', $^X, $script, '7.011', 'test skipped version' or die $!;
my $skip_commands = do { local $/; <$skip> };
ok( close($skip), 'prepare a release after a skipped version' );
chdir $cwd or die $!;
like(
    $skip_commands, qr/--version '7\.008' --check/,
    'review the last released version, not the skipped one'
);
done_testing;
