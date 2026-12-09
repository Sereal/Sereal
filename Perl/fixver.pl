use strict;
use warnings;
use Getopt::Long;

my @files = qw(
    Decoder/lib/Sereal/Decoder.pm
    Encoder/lib/Sereal/Encoder.pm
    Decoder/lib/Sereal/Decoder/Constants.pm
    Encoder/lib/Sereal/Encoder/Constants.pm
    Encoder/Makefile.PL
    Sereal/lib/Sereal.pm
    Sereal/Makefile.PL
    Path/lib/Sereal/Path.pm
    Path/lib/Sereal/Path/Constants.pm
    Path/Iterator/lib/Sereal/Path/Iterator.pm
    Path/Tie/lib/Sereal/Path/Tie.pm
    Merger/lib/Sereal/Merger.pm
    Merger/lib/Sereal/Merger/Constants.pm
    Splitter/lib/Sereal/Splitter.pm
    Splitter/lib/Sereal/Splitter/Constants.pm
);

# The ancillary distributions release with the core at the same version
# and test against the matching Encoder and Decoder.
my @ancillaries         = qw(Path Merger Splitter);
my @test_requires_files = map { "$_/Makefile.PL" } @ancillaries;

my @changes_files = ( qw(
        Decoder/Changes
        Encoder/Changes
        Sereal/Changes
    ),
    map { "$_/Changes" } @ancillaries
);

my $to = shift @ARGV;

die "usage: MAJOR.MINOR_(DEV) REASON" if !$to;
my $reason = join " ", @ARGV;
die "usage: $0 VERSION REASON" if !$reason;

sub shell_quote {
    my ($value) = @_;
    $value =~ s/'/'\\''/g;
    return "'$value'";
}

my ( $major, $minor, $dev ) = split /[_.]/, $to;

$to =
    $dev
    ? sprintf "%d.%03d_%03d", $major, $minor, $dev
    : sprintf "%d.%03d", $major, $minor;

# Review the preceding published stable release, including when preparing
# a developer release or repeating this command for the same target.
my %previous;
for my $file (@changes_files) {
    open my $fh, '<', $file or die "Failed to read '$file': $!";
    my $found;
    while ( my $line = <$fh> ) {
        next unless $line =~ /^(\d+\.\d{3})\s*$/;
        my $version = $1;
        next if $version eq $to;

        # A skipped version, such as 7.010, has an entry saying so.
        my $entry = <$fh> // '';
        next if $entry =~ /^\s*\*\s*Not released\b/;
        $previous{$version} = 1;
        $found = 1;
        last;
    }
    die "No preceding stable release in $file\n" unless $found;
}
die "Changelogs must agree on the previous stable release\n" unless keys(%previous) == 1;
my ($previous_version) = keys %previous;
my $previous_argument = shell_quote($previous_version);

foreach my $file (@changes_files) {
    open my $in, "<", $file
        or die "Failed to open for read '$file': $!";
    local $/;
    my $changes = <$in>;
    close $in;

    next if $changes =~ /^\Q$to\E\s*$/m;

    # Match the file's own bullet indent: the ancillary changelogs use two
    # spaces, the core ones four.
    my ($indent) = $changes =~ /^(?:Unreleased|\d+\.\d{3}(?:_\d{3})?)[ \t]*\r?\n( +)\* /m;
    $indent //= '    ';
    my $entry = "$to\n$indent* $reason\n\n";
    if ( $changes =~ /^Unreleased[ \t]*\r?$/m ) {
        $changes =~ s/^Unreleased[ \t]*\r?\n/$to\n$indent* $reason\n/m;
    }
    elsif ( $changes =~ /^\d+\.\d{3}(?:_\d{3})?\s*$/m ) {
        substr $changes, $-[0], 0, $entry;
    }
    else {
        $changes .= "\n" unless $changes =~ /\n\z/;
        $changes .= $entry;
    }

    open my $out, ">", $file
        or die "Failed to open for write '$file': $!";
    print $out $changes;
    close $out;
}

my %special = ( 'Sereal/lib/Sereal.pm' => $to );

foreach my $file (@files) {
    my $to_str = $special{$file} || $to;
    open my $in, "<", $file
        or die "Failed to open for read '$file': $!";
    unlink $file;
    open my $out, ">", $file
        or die "Failed to open for write '$file': $!";
    while (<$in>) {
        s/(\$VERSION\s*=\s*)'[^']+'/$1'$to_str'/g;
        if ( $special{$file} ) {
            s/(Sereal::(En|De)coder) (\d+\.\d+(?:_\d+)?)/$1 $to/g;
        }
        print $out $_;
    }
}

foreach my $file (@test_requires_files) {
    open my $in, "<", $file
        or die "Failed to open for read '$file': $!";
    local $/;
    my $text = <$in>;
    close $in;
    my $count = $text =~ s/('Sereal::(?:En|De)coder'\s*=>\s*)'[^']+'/$1'$to'/g;
    die "No Encoder and Decoder prerequisites in '$file'\n" unless $count == 2;
    open my $out, ">", $file
        or die "Failed to open for write '$file': $!";
    print $out $text;
    close $out;
}

my $subject             = shell_quote("Release v$to - $reason");
my $decoder_tag_message = shell_quote("Release Sereal::Decoder version $to ($reason)");
my $encoder_tag_message = shell_quote("Release Sereal::Encoder version $to ($reason)");
my $wrapper_tag_message = shell_quote("Release Sereal version $to ($reason)");
my $ancillary_tags      = join "",
    map {
    sprintf "git tag Sereal-%s-%s -m%s &&\n", $_, $to,
        shell_quote("Release Sereal::$_ version $to ($reason)")
    } @ancillaries;
my $ancillary_tarballs = join " ", map { "$_/Sereal-$_-$to.tar.gz" } @ancillaries;

# test_ancillary.pl builds the ancillaries against the core blibs that
# clean_make_all leaves behind, so it must run after it.
print <<"EOF_TEXT";

perl cpantesters/fetch-reports.pl --version $previous_argument --check &&
./clean_regen_and_tidy &&
./clean_make_all &&
perl author_tools/test_ancillary.pl --jobs 8 --report "\${TMPDIR:-/tmp}/ancillary-corpus-$to.json" &&
perl author_tools/encoder_compat_matrix.pl &&
git-compose-commit --subject $subject -a &&
git push &&
perl author_tools/check_release_ci.pl &&
git tag Sereal-Decoder-$to -m$decoder_tag_message &&
git tag Sereal-Encoder-$to -m$encoder_tag_message &&
git tag Sereal-$to -m$wrapper_tag_message &&
${ancillary_tags}git push --tags &&
cpan-upload-http -verbose Encoder/Sereal-Encoder-$to.tar.gz Decoder/Sereal-Decoder-$to.tar.gz Sereal/Sereal-$to.tar.gz $ancillary_tarballs

EOF_TEXT
