#!perl
use strict;
use warnings;
use Sereal::Decoder;
use Sereal::Decoder::Constants;

use Test::More tests => 1;
my $report = $ENV{PERL_CORE} ? \&note : \&diag;    # keep core test runs quiet
$report->( "Perl Regexp Internals Type = ", Sereal::Decoder::regexp_internals_type() );
pass();
