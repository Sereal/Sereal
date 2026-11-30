use 5.014;
use strict;
use warnings;

use Config;
use Cwd qw(abs_path);
use ExtUtils::CBuilder;
use File::Spec;
use File::Temp qw(tempdir);
use FindBin;
use Test::More;

my $root = abs_path( shift || "$FindBin::Bin/.." );
die "Unexpected arguments: @ARGV\n" if @ARGV;
my $work    = tempdir( 'sereal-trace-XXXXXXXX', TMPDIR => 1, CLEANUP => 1 );
my $builder = ExtUtils::CBuilder->new( quiet => 1 );
plan skip_all => 'C compiler unavailable' unless $builder->have_compiler;

my %definitions;
for my $file (
    qw(Path/srl_path.c Path/Iterator/srl_iterator.c Merger/srl_merger.c Splitter/srl_splitter.c shared/srl_stack.h)
    )
{
    open my $fh, '<', "$root/$file" or die "$file: $!";
    while ( my $line = <$fh> ) {
        next
            unless $line =~
            /^#\s*define\s+(SRL_(?:PATH|ITER|MERGER|SPLITTER|STACK)_TRACE(?:_WITH_POSITION)?)\(/;
        my $name       = $1;
        my $definition = $line;
        while ( $line =~ /\\\n\z/ ) {
            $line = <$fh>;
            die "Unterminated $name\n" unless defined $line;
            $definition .= $line;
        }
        push @{ $definitions{$name} }, $definition;
    }
    close $fh or die "$file: $!";
}
is( scalar keys %definitions, 6, 'extract all production trace macros' );

for my $enabled ( 0, 1 ) {
    my $source = File::Spec->catfile( $work, "trace-$enabled.c" );
    open my $fh, '>', $source or die "$source: $!";
    print {$fh} <<'C_SOURCE';
#ifdef SEREAL_TRACE_SYNTAX_ONLY
typedef struct trace_file FILE;
extern FILE *stderr;
extern int fprintf(FILE *, const char *, ...);
extern int fputc(int, FILE *);
extern FILE *freopen(const char *, const char *, FILE *);
#else
# include <stdio.h>
#endif
#define STMT_START do
#define STMT_END while (0)
#define UVuf "lu"
typedef unsigned long UV;
struct iterator { int *pbuf; };
#define SRL_RDR_POS_OFS(buf) (*(buf))
#define SRL_RDR_BODY_POS_OFS(buf) (*(buf) - 1)
static const char *srl_debug_tabulator(struct iterator *iter) { (void)iter; return ""; }
C_SOURCE
    for my $name ( sort keys %definitions ) {
        print {$fh} $definitions{$name}[ $enabled ? 0 : -1 ];
    }
    print {$fh} <<'C_SOURCE';
int main(int argc, char **argv) {
    int count = 0, position = 7;
    struct iterator object = { &position };
    struct iterator *iter = &object;
    if (argc != 2 || !freopen(argv[1], "w", stderr)) return 2;
    (void)iter;
    SRL_PATH_TRACE("plain"); SRL_PATH_TRACE("value=%d", ++count);
    SRL_STACK_TRACE("plain"); SRL_STACK_TRACE("value=%d", ++count);
    SRL_ITER_TRACE("plain"); SRL_ITER_TRACE("value=%d", ++count);
    SRL_ITER_TRACE_WITH_POSITION("plain"); SRL_ITER_TRACE_WITH_POSITION("value=%d", ++count);
    SRL_MERGER_TRACE("ignored=%d", ++count);
    SRL_SPLITTER_TRACE("ignored=%d", ++count);
C_SOURCE
    print {$fh} 'return count == ', ( $enabled ? 4 : 0 ), " ? 0 : 1;\n}\n";
    close $fh or die "$source: $!";
    if ( defined $ENV{SEREAL_TRACE_MSVC} ) {
        my $status = system { $ENV{SEREAL_TRACE_MSVC} } $ENV{SEREAL_TRACE_MSVC},
            '/nologo', '/TC', '/std:c11', '/Zs', '/DSEREAL_TRACE_SYNTAX_ONLY', $source;
        is( $status, 0, "trace=$enabled MSVC syntax check" );
    }
    my $flags  = $Config{gccversion} ? '-std=c99 -pedantic-errors' : '';
    my $object = eval { $builder->compile( source => $source, extra_compiler_flags => $flags ) };
    ok( defined $object, "trace=$enabled compiles without GNU variadic extensions" )
        or do { diag($@); next };
    my $executable = eval { $builder->link_executable( objects => $object ) };
    ok( defined $executable, "trace=$enabled links" ) or do { diag($@); next };
    my $log    = File::Spec->catfile( $work, "trace-$enabled.log" );
    my $status = system {$executable} $executable, $log;
    is( $status, 0, "trace=$enabled argument evaluation is correct" );
    open my $out, '<', $log or die "$log: $!";
    my @lines = <$out>;
    close $out or die "$log: $!";
    is( scalar @lines, $enabled ? 8 : 0, "trace=$enabled output line count" );
    like(
        join( '', @lines ), qr/value=4 \(ofs 7 body_ofs 6\)/,
        'position trace forwards format arguments'
    ) if $enabled;
}
done_testing();
