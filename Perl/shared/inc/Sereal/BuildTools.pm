package    #
    inc::Sereal::BuildTools;
use strict;
use warnings;

use Config;
use constant OSNAME => $^O;

my %bare_minimum_files = map { $_ => 1 } qw{
    typemap
    ppport.h
    srl_stack.h
    srl_common.h
    srl_inline.h
    srl_taginfo.h
    srl_protocol.h
    srl_reader_error.h
    srl_reader_types.h
    inc/Sereal/BuildTools.pm
    inc/Devel/CheckLib.pm
    inc/Sereal
    inc/Devel
    inc
};

sub link_files {
    my $shared_dir    = shift;
    my $mode          = shift || "";
    my $exclude_tests = $mode eq "without_tests";
    my $tests_only    = $mode eq "tests_only";
    my $bare_minimum  = $mode eq "bare_minimum";
    my $test_lib_only = $mode eq "test_lib";        # shared test helpers, not the test suites

    # This fires from a git source tree only.
    # Right now, all devs are on Linux. Feel free to make portable.
    eval {
        # overwrite by default
        require File::Find;
        require File::Path;
        require File::Spec;
        require File::Basename;
        my $project_root = File::Spec->rel2abs('.');
        my $shared_root  = File::Spec->rel2abs( $shared_dir, $project_root );
        File::Find::find( {
                no_chdir => 1,
                wanted   => sub {
                    my $source_path = $_;
                    s/^\Q$shared_dir\E\/?// or die $_;
                    return unless $_;
                    return if $exclude_tests && m#^/?t/#;
                    return if $test_lib_only && m#^/?t/# && !m#^/?t/lib(?:/|$)#;
                    return if $tests_only    && !m#^/?t/#;
                    return if $bare_minimum  && !exists $bare_minimum_files{$_};

                    if ( -d $source_path ) {
                        File::Path::mkpath($_);
                    }
                    elsif ( -f $source_path ) {
                        return if $source_path =~ /(?:\.bak|\.sw[po]|~)$/;
                        my $relative_path = $_;
                        my $target_path   = File::Spec->catfile(
                            $project_root,
                            File::Spec->splitdir($relative_path) );
                        my $source_abs = File::Spec->catfile(
                            $shared_root,
                            File::Spec->splitdir($relative_path) );
                        if ( OSNAME eq 'MSWin32' ) {
                            return if -e $target_path;
                            die "link($source_abs, $target_path) failed: $!"
                                unless link( $source_abs, $target_path );    #only NTFS implements it
                        }
                        else {
                            my $target_dir  = File::Basename::dirname($target_path);
                            my $link_target = File::Spec->abs2rel( $source_abs, $target_dir );
                            symlink( $link_target, $target_path );
                        }
                    }
                },
            },
            $shared_dir
        );
        1;
    } or warn $@;
}

sub generate_constant_includes {

    # no-op
}

# csnappy releases up to at least its 2021 snapshot take the missing offset
# bytes of a truncated copy from stale input, so a malformed stream can
# decode as data; the bundled copy rejects it. Decompress such a stream,
# the one Decoder/t/959_regr_snappy_truncated_copy.t uses, and keep an
# installed library only if it fails. A probe that cannot run, as when
# cross-compiling, also falls back to the bundled code.
sub csnappy_rejects_truncated_copy {
    my $ok = Devel::CheckLib::check_lib(
        lib      => 'csnappy',
        header   => 'csnappy.h',
        function => <<'EOF_C',
static const char in[] = "\x04\x64\x00\x0a\x01";
char out[8];
uint32_t olen = sizeof(out);
return csnappy_decompress_noheader(in, 5, out, &olen) == CSNAPPY_E_DATA_MALFORMED ? 0 : 1;
EOF_C
    );
    print "Installed csnappy accepts a truncated copy offset\n" unless $ok;
    return $ok;
}

# Prefer external csnappy and miniz libraries over the bundled ones.
sub check_external_libraries {
    my ( $libs, $defines, $objects, $subdirs ) = @_;

    # A Perl core build runs Makefile.PL with miniperl, which cannot load the
    # File::Temp that Devel::CheckLib needs. A module bundled with perl should
    # not depend on whichever of these libraries the build host has anyway.
    local $ENV{SEREAL_USE_BUNDLED_LIBS} = 1 if $ENV{PERL_CORE};
    require Devel::CheckLib unless $ENV{SEREAL_USE_BUNDLED_LIBS};

    $$libs .= ' -L/usr/local/lib'
        if $^O =~ /openbsd/;

    if (
           !$ENV{SEREAL_USE_BUNDLED_LIBS}
        && !$ENV{SEREAL_USE_BUNDLED_CSNAPPY}
        && Devel::CheckLib::check_lib(
            lib    => 'csnappy',
            header => 'csnappy.h'
        )
        && csnappy_rejects_truncated_copy() )
    {
        print "Using installed csnappy library\n";
        $$libs    .= ' -lcsnappy';
        $$defines .= ' -DHAVE_CSNAPPY';
    }
    else {
        print "Using bundled csnappy code\n";
    }

    if (
           !$ENV{SEREAL_USE_BUNDLED_LIBS}
        && !$ENV{SEREAL_USE_BUNDLED_MINIZ}
        && Devel::CheckLib::check_lib(
            lib    => 'miniz',
            header => 'miniz.h'
        ) )
    {
        print "Using installed miniz library\n";
        $$libs    .= ' -lminiz';
        $$defines .= ' -DHAVE_MINIZ';
    }
    else {
        print "Using bundled miniz code\n";
        $$objects .= ' miniz$(OBJ_EXT)';
    }

    if (
           !$ENV{SEREAL_USE_BUNDLED_LIBS}
        && !$ENV{SEREAL_USE_BUNDLED_ZSTD}
        && Devel::CheckLib::check_lib(
            lib    => 'zstd',
            header => 'zstd.h'
        ) )
    {
        print "Using installed zstd library\n";
        $$libs    .= ' -lzstd';
        $$defines .= ' -DHAVE_ZSTD';
    }
    else {
        print "Using bundled zstd code\n";
        push @{$subdirs}, 'zstd';
        $$objects .= ' zstd/libzstd$(OBJ_EXT)';
    }
}

# For a distribution that links the objects built in another directory
# (Sereal::Path and Sereal::Path::Tie link Sereal::Path::Iterator's): add the
# installed libraries to link with, or else the bundled objects from $dir.
sub check_external_libraries_from_dir {
    my ( $libs, $defines, $objects, $dir ) = @_;
    my $dir_objects = '';
    check_external_libraries( $libs, $defines, \$dir_objects, [] );
    $$objects .= join '', map { " $dir/$_" } split ' ', $dir_objects;
}

sub build_defines {
    my (@defs) = @_;

    my $defines = join(
        " ", map { "-D$_" . ( defined $ENV{$_} ? "=$ENV{$_}" : '' ) }
            grep { exists $ENV{$_} } ( qw(NOINLINE DEBUG MEMDEBUG NDEBUG), @defs ) );

    $defines .= " -DNDEBUG" unless $ENV{DEBUG};

    if ( $Config{usequadmath} ) {
        $defines .= " -DHAS_QUADMATH";
    }
    elsif ( $Config{uselongdouble} ) {
        $defines .= " -DHAS_LONGDOUBLE";
    }

    if ( $Config{osname} eq 'hpux' && not $Config{gccversion} ) {

        # HP-UX cc does not support inline.
        # Or rather, it does, but it depends on the compiler flags,
        # assumedly -AC99 instead of -Ae would work.
        # But we cannot change the compiler config too much from
        # the one that was used to compile Perl,
        # so we just fake the inline away.
        $defines .= " -Dinline= ";
    }

    $defines .= " -DMINIZ_NO_STDIO";
    if ( $ENV{USE_UNALIGNED} ) {
        $defines .= " -DMINIZ_USE_UNALIGNED_LOAD_AND_STORE=1";
        $defines .= " -DMINIZ_UNALIGNED_USE_MEMCOPY";
    }

    return $defines;
}

sub build_optimize {
    my $cc_flags = shift || {};

    my $catch_violations = exists $cc_flags->{catch_violations} ? $cc_flags->{catch_violations} : 1;

    my $OPTIMIZE;

    my $clang = 0;
    if ( $Config{gccversion} ) {
        $OPTIMIZE = '-O3';
        if ( $Config{gccversion} =~ /[Cc]lang/ ) {    # clang.
            $clang = 1;
        }

        my $gccversion = 0;
        if ( $Config{gccversion} =~ /^(\d+\.\d+)/ ) {
            $gccversion = $1;
        }

        if ( $] < 5.035005 && $catch_violations && ( $clang || $gccversion >= 4.3 ) ) {

            # v5.35.5 enables some C99 features including mixed declarations and code,
            # and uses them in inline.h, hence we can't enable this warning flag
            # without generating false positive warnings.
            # Earlier versions of perl support older compilers that are strict C89,
            # hence we still need to avoid mixed declarations and code, hence
            # enable this warning on earlier perls so that we can still spot problems.

            # -Werror= introduced in GCC 4.3
            # For trapping C++ // comments we would need -std=c89 (aka -ansi)
            # but that may be asking too much of different platforms.
            $OPTIMIZE .= ' -Werror=declaration-after-statement ';
        }

    }
    elsif ( $Config{osname} eq 'MSWin32' ) {
        $OPTIMIZE = '-O2 -W4';
    }
    else {
        $OPTIMIZE = $Config{optimize};
    }

    if ( $ENV{DEBUG} ) {
        $OPTIMIZE .= ' -g';
        if ( $ENV{DEBUG} > 0 && $Config{gccversion} ) {
            $OPTIMIZE .= ' -Wextra'      if $ENV{DEBUG} > 1;
            $OPTIMIZE .= ' -pedantic'    if $ENV{DEBUG} > 5;                  # not pretty
            $OPTIMIZE .= ' -Weverything' if ( $ENV{DEBUG} > 6 && $clang );    # really not pretty
        }
    }

    # Older Apple Clang releases do not recognize this warning. Probe with
    # unknown warnings promoted to errors before adding the suppression (#302).
    # Devel::CheckLib cannot run under the miniperl of a Perl core build.
    if ( $clang && !$ENV{PERL_CORE} ) {
        require Devel::CheckLib;
        if (
            Devel::CheckLib::check_lib(
                header      => 'stddef.h',
                ccflags     => '-Werror=unknown-warning-option -Wno-compound-token-split-by-macro',
                not_execute => 1,
            ) )
        {
            $OPTIMIZE .= " -Wno-compound-token-split-by-macro";
        }
    }

    return $OPTIMIZE;
}

sub WriteMakefile {
    require ExtUtils::MakeMaker;

    #Original by Alexandr Ciornii, modified by Yves Orton
    my %params = @_;

    # At build time use make AR=...; MakeMaker's normal AR assignment
    # takes precedence over an environment value supplied only to make.
    $params{AR} = $ENV{AR}
        if !exists $params{AR} && defined $ENV{AR} && length $ENV{AR};
    my $eumm_version = $ExtUtils::MakeMaker::VERSION;
    $eumm_version = eval $eumm_version;
    die "EXTRA_META is deprecated" if exists $params{EXTRA_META};
    die "License not specified"    if not exists $params{LICENSE};
    if ( $params{TEST_REQUIRES} and $eumm_version < 6.6303 ) {
        $params{BUILD_REQUIRES} =
            { %{ $params{BUILD_REQUIRES} || {} }, %{ $params{TEST_REQUIRES} } };
        delete $params{TEST_REQUIRES};
    }
    if ( $params{BUILD_REQUIRES} and $eumm_version < 6.5503 ) {

        #EUMM 6.5502 has problems with BUILD_REQUIRES
        $params{PREREQ_PM} = { %{ $params{PREREQ_PM} || {} }, %{ $params{BUILD_REQUIRES} } };
        delete $params{BUILD_REQUIRES};
    }
    if ( $params{CONFIGURE_REQUIRES} and $eumm_version < 6.52 ) {
        $params{PREREQ_PM} = { %{ $params{PREREQ_PM} || {} }, %{ $params{CONFIGURE_REQUIRES} } };
        delete $params{CONFIGURE_REQUIRES};
    }
    delete $params{MIN_PERL_VERSION} if $eumm_version < 6.48;
    delete $params{META_MERGE}       if $eumm_version < 6.46;
    delete $params{META_ADD}         if $eumm_version < 6.46;
    delete $params{LICENSE}          if $eumm_version < 6.31;
    delete $params{AUTHOR}           if $] < 5.005;
    delete $params{ABSTRACT_FROM}    if $] < 5.005;
    delete $params{BINARY_LOCATION}  if $] < 5.005;
    delete $params{OPTIMIZE}         if $^O eq 'MSWin32';

    # MakeMaker moves MY methods into each generated class and replaces
    # them with forwarding stubs. Nested Makefile.PL files may require this
    # module from the cache, so reinstall the overrides for every call.
    _install_makefile_methods();
    ExtUtils::MakeMaker::WriteMakefile(%params);
}

sub _subdir_x {
    my ( $self, $dir ) = @_;
    return "subdirs :: sereal_iterator_build\n"
        if $dir eq 'Iterator' && $self->{NAME} eq 'Sereal::Path';
    return "subdirs :: sereal_tie_build\n"
        if $dir eq 'Tie' && $self->{NAME} eq 'Sereal::Path';
    return $self->MM::subdir_x($dir) if $dir ne 'zstd';

    # Both subdirectory builds and linking must use the same archive
    # target, so parallel make starts only one recursive Zstd build.
    return 'subdirs :: zstd/libzstd$(OBJ_EXT)' . "\n";
}

sub _postamble {
    my ($self) = @_;
    my $text = '';

    # Path and Tie link objects owned by Iterator. Route their object
    # dependencies and Path's subdirectory build through the same target.
    my $iterator_dir =
          $self->{NAME} eq 'Sereal::Path'      ? 'Iterator'
        : $self->{NAME} eq 'Sereal::Path::Tie' ? '../Iterator'
        :                                        undef;
    if ( defined $iterator_dir ) {
        my @objects = grep { m{^\Q$iterator_dir\E/} } split /\s+/, $self->{OBJECT};
        $text .= "sereal_iterator_build: $iterator_dir/Makefile FORCE\n";
        $text .= "\tcd $iterator_dir && \$(MAKE) all\n\n";
        $text .= join( ' ', @objects ) . " : sereal_iterator_build\n";
        $text .= "\t\$(NOECHO) \$(NOOP)\n\n";
        if ( $self->{NAME} eq 'Sereal::Path' ) {
            $text .= "sereal_tie_build: sereal_iterator_build Tie/Makefile FORCE\n";
            $text .= "\tcd Tie && \$(MAKE) all\n\n";
        }
    }

    # Let the child make check its source dependencies on every build.
    $text .= <<'MAKE_FRAG' if grep { $_ eq 'zstd' } @{ $self->{DIR} || [] };
zstd/libzstd$(OBJ_EXT): zstd/Makefile FORCE
	cd zstd && $(MAKE) all "AR=$(AR)"
MAKE_FRAG
    return $text;
}

sub _install_makefile_methods {
    no warnings 'redefine';
    *MY::subdir_x  = \&_subdir_x;
    *MY::postamble = \&_postamble;
}

_install_makefile_methods();

1;
