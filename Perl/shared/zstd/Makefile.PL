use 5.008;

use strict;
use warnings;
use Config;
use Data::Dumper;

print "# Running zstd/Makefile.PL\n";
my @c_files = (
    glob('common/*.c'),
    glob('compress/*.c'),
    glob('decompress/*.c') );
my @S_files = (
    glob('common/*.S'),
    glob('compress/*.S'),
    glob('decompress/*.S') );

my @source_files = @c_files;
my $disable_asm  = "";
my $use_config_ccflags =
       $ENV{SEREAL_ZSTD_USE_CONFIG_CCFLAGS}
    || $Config{osname} eq 'aix'
    || $Config{cc} =~ /\b(?:xlc|xlclang|ibm)\b/i;
my $zstd_cflags =
      $use_config_ccflags
    ? $Config{ccflags}
    : '-fPIC -Wall -Wextra -Wcast-qual -Wcast-align -Wshadow -Wstrict-aliasing=1 '
    . '-Wswitch-enum -Wdeclaration-after-statement -Wstrict-prototypes -Wundef '
    . '-Wpointer-arith';
if ( $ENV{NO_ASM} || $ENV{ZSTD_DISABLE_ASM} ) {
    $disable_asm = "CPPFLAGS += -DZSTD_DISABLE_ASM\n";
}
else {
    push @source_files, @S_files;
}
my $is_gcc = ( $Config{cc} =~ /gcc/ || $Config{gccversion} );
my $ar     = defined $ENV{AR} && length $ENV{AR} ? $ENV{AR} : ( $Config{ar} || 'ar' );

# The generated Makefile runs this perl to remove files. Within a Perl core
# build that perl is an uninstalled miniperl which finds its library only
# through the paths it runs with now, so pass them along explicitly.
my $rm_inc = '';
if ( $ENV{PERL_CORE} ) {
    require File::Spec;
    my %seen;
    $rm_inc = join '', map { qq{ "-I$_"} }
        grep { !$seen{$_}++ }
        map  { File::Spec->rel2abs($_) }
        grep { !ref $_ && $_ ne '.' && -d $_ } @INC;
}
my $rm = qq{"$^X"$rm_inc -MExtUtils::Command -e rm_f --};

my @targets;
my @o_files;
foreach my $source_file (@source_files) {
    ( my $o_file = $source_file ) =~ s/\.[cS]$/.o/;
    $o_file =~ s!^.*?/!!;
    my $extra_flags = "";
    if ( $source_file =~ /zstd_decompress_block/ && $is_gcc ) {
        $extra_flags = "-fno-tree-vectorize";
    }
    push @targets, sprintf "%s : %s\n\t\$(CC) \$(CPPFLAGS) \$(CFLAGS) %s -c %s\n",
        $o_file, $source_file, $extra_flags, $source_file;
    push @o_files, $o_file;
}

open( my $fh, '>', "Makefile" ) or die $!;
print $fh q{
# ################################################################
# Copyright (c) 2016-present, Yann Collet, Facebook, Inc.
# All rights reserved.
#
# This source code is licensed under the BSD-style license found in the
# LICENSE file in the root directory of this source tree. An additional grant
# of patent rights can be found in the PATENTS file in the same directory.
# ################################################################
#
# This file is modified version (unnecessary parts are removed) of
# original Makefile provided in zstd repository. The message above
# refers to the contents of the original repository which can be
# found at the following URL:
#
# https://github.com/facebook/zstd/blob/dev/lib/Makefile
#
# Used under the GPL V2. Gracious thanks to Facebook and Yann Collet
# for making this available for public use.

CC       = } . $Config{cc} . q{
CPPFLAGS+= -I. -I./common -DXXH_NAMESPACE=ZSTD_
CFLAGS  ?= -O3
CFLAGS  += } . $zstd_cflags . q{
CFLAGS  += $(MOREFLAGS)
ifneq ($(filter default undefined,$(origin AR)),)
AR       = } . $ar . q{
endif
ARFLAGS  = rcs
RM       = } . $rm . q{

ZSTD_FILES := } . join( ' ', @o_files ) . q{

CPPFLAGS += -DZSTD_LEGACY_SUPPORT=0

} . $disable_asm . q{

.PHONY: default all clean test test_dynamic lib

all: lib

test:
test_dynamic:

default: lib

} . join( "\n", @targets ) . q{

libzstd.o: $(ZSTD_FILES)
	@echo compiling static library
	$(RM) libzstd.o
	$(AR) $(ARFLAGS) libzstd.o $(ZSTD_FILES)

lib: libzstd.o

clean:
	$(RM) core *.o *.a *.gcda
	@echo Cleaning zstd library completed
};
