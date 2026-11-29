#!perl
use 5.014;
use strict;
use warnings;

use Config;
use File::Spec;
use File::Temp qw(tempfile);
use Test::More;
use Sereal::Decoder ();
use Sereal::Encoder qw(encode_sereal);

plan skip_all => 'requires the dlopen loader with global visibility'
    unless $Config{dlsrc} eq 'dl_dlopen.xs';

my @include = map { File::Spec->rel2abs($_) } grep { !ref } @INC;
my ($library) =
    grep { -f $_ }
    map  { File::Spec->catfile( $_, 'auto', 'Sereal', 'Decoder', "Decoder.$Config{dlext}" ) }
    @include;
ok( defined $library, 'locate the core Decoder shared library' );
BAIL_OUT('Cannot locate the required core Decoder library') unless defined $library;

# Exec a separate interpreter: loading Decoder locally in the harness must
# not hide the global-loader ordering exercised by this regression.
my ( $file, $script ) = tempfile( 'sereal-global-decoder-XXXXXXXX', SUFFIX => '.pl', UNLINK => 1 );
print {$file} <<'CHILD' or die "Cannot write loader regression: $!";
use strict;
use warnings;
BEGIN {
    require DynaLoader;
    DynaLoader::dl_load_file(shift @ARGV, 1) or die DynaLoader::dl_error();
}
use Sereal::Decoder;
use Sereal::Path::Iterator;
use Scalar::Util qw(blessed);

my $packet = pack 'H*', shift @ARGV;
my $baseline = Sereal::Decoder::decode_sereal($packet);
die 'Core baseline did not decode the object' unless blessed($baseline->[1]) eq 'Foo';
for (1 .. 10) {
    my $iterator = Sereal::Path::Iterator->new($packet);
    $iterator->step_in;
    $iterator->next;
    die 'Embedded decoder lost object context' unless blessed($iterator->decode) eq 'Foo';
    my $whole = Sereal::Decoder::decode_sereal($packet);
    die 'Core decoder changed after partial decoding' unless blessed($whole->[1]) eq 'Foo';
}
CHILD
close $file or die "Cannot close loader regression: $!";
my $shared     = bless [1], 'Foo';
my $packet_hex = unpack 'H*', encode_sereal( [ $shared, $shared ] );
system {$^X} $^X, ( map { "-I$_" } @include ), $script, $library, $packet_hex;
is( $?, 0, 'embedded and globally loaded core Decoder retain independent state' );
done_testing;
