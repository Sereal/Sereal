#!/usr/bin/env perl
# Write the Perl-encoded documents that test/test_perl_fixtures.rb decodes.
#
#   perl -Mblib... test/perl/make_fixtures.pl test/fixtures/perl
#
# Run it with Sereal::Encoder 7.009 or later. FLOAT_128 cases need a
# quadmath perl and are skipped elsewhere. The Ruby test holds the
# expected values, so the two files must change together.
use strict;
use warnings;
use Config;
use Scalar::Util qw(weaken);
use Sereal::Encoder 7.009;

my $dir = shift or die "usage: $0 OUTPUT_DIRECTORY\n";
-d $dir or die "$dir is not a directory\n";

sub write_doc {
    my ($name, $data, %opt) = @_;
    my $doc = Sereal::Encoder->new({%opt})->encode($data);
    open my $fh, '>:raw', "$dir/$name.srl" or die "$dir/$name.srl: $!";
    print {$fh} $doc;
    close $fh or die $!;
}

my $shared = [ 1, 2 ];
my $text   = "shared text";
my %cases  = (
    floats   => [ 0.5, -2.25, 0.1, 1e300, 5e-324, 9**9**9, -9**9**9, 0.0 ],
    integers => [ -1, -16, -17, -300, -9223372036854775808, 18446744073709551615, 15, 16 ],
    booleans => [ !!1, !!0 ],
    undefs   => [ undef, \undef ],
    vstrings => [ v1.2.3, v65.66.67, v300.1 ],
    strings  => [ "plain", "\x{e9}t\x{e9}", do { my $s = "\x{e9}t\x{e9}"; utf8::upgrade($s); $s }, "\x{263a}", "x" x 40 ],
    shared   => [ $shared, $shared, $text, $text ],
    big      => { map { ("key$_" => [ ($_) x 20 ]) } 1 .. 20 },
    object   => bless({ a => 1 }, 'Some::Class'),
);
{
    my $parent = { name => 'parent' };
    my $child  = { parent => $parent };
    weaken($child->{parent});
    $cases{weak} = [ $parent, $child ];
}

for my $proto (1 .. 7) {
    write_doc("basic-v$proto", [ 1, -17, "abc", 1.5, [ 2 ] ], protocol_version => $proto);
}
write_doc('v1-snappy', [ $shared, $shared, 'abc' x 30 ], protocol_version => 1, compress => Sereal::Encoder::SRL_SNAPPY, compress_threshold => 0);
write_doc("v7-$_", $cases{$_}) for sort keys %cases;
write_doc('v7-snappy', $cases{big}, compress => Sereal::Encoder::SRL_SNAPPY, compress_threshold => 0);
write_doc('v7-zlib',   $cases{big}, compress => Sereal::Encoder::SRL_ZLIB, compress_threshold => 0);
write_doc('v7-zstd',   $cases{big}, compress => Sereal::Encoder::SRL_ZSTD, compress_threshold => 0);

if ($Config{nvtype} eq '__float128') {
    write_doc('v7-float128', [ 0.1, 1 / 3, 2**-1074 / 2, 1e-4940 ]);
    write_doc('v6-float128', [ 0.1, 1 / 3 ], protocol_version => 6);
}
