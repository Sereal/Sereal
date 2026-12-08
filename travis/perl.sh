#!/usr/bin/env bash

set -Eeuo pipefail

perl -V

cpanm Test::Deep
cpanm Test::Differences
cpanm Test::Exception
cpanm Test::LongString
cpanm Test::Warn
# The Encoder and Decoder tests use Test2-Suite, core only from Perl 5.40.
cpanm Test2::Tools::Warnings Test2::Compare
# Exclude Test::MemoryGrowth on Perl 5.30, including dependency self-tests.
if [[ "${SEREAL_CI_SKIP_MEMORY_GROWTH:-0}" != 1 ]] &&
    perl -e 'exit($] >= 5.030 && $] < 5.031 ? 1 : 0)'; then
    # Its five-call counter self-test can mistake ordinary allocator
    # expansion for growth on older threaded Perls. Install the helper
    # without its self-tests; Sereal's memory-growth regression runs below.
    cpanm --verbose --notest Test::MemoryGrowth
    perl -MTest::MemoryGrowth -e 1
fi

perl Perl/author_tools/test_csnappy.t
perl Perl/author_tools/test_ancillary_trace.t

pushd Perl/Decoder
perl Makefile.PL
make
popd

pushd Perl/Encoder
perl Makefile.PL
make
popd

export PERL5LIB="$PWD/Perl/Decoder/blib/lib:$PWD/Perl/Decoder/blib/arch:$PWD/Perl/Encoder/blib/lib:$PWD/Perl/Encoder/blib/arch${PERL5LIB:+:$PERL5LIB}"

pushd Perl/Decoder
make test
popd

pushd Perl/Encoder
make test
popd

pushd Perl/Sereal
perl Makefile.PL
make test
popd
