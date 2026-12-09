#!/usr/bin/env perl
use 5.014;
use strict;
use warnings;

use FindBin;
use File::Spec;
use lib "$FindBin::Bin/../shared/t/lib";
use Cwd          qw(abs_path);
use Getopt::Long qw(GetOptions);
use JSON::PP     ();
use Scalar::Util qw(reftype blessed);
use Sereal::Decoder;
use Sereal::Encoder;
use Sereal::Merger;
use Sereal::Path;
use Sereal::Path::Iterator;
use Sereal::Path::Tie;
use Sereal::Splitter;
use Sereal::TestSet::Corpus qw(source_names packet_names read_packet);

# The corpus holds checksummed packets but no keys for them. This compares
# decoded values, not authentication, so every decoder skips verification
# rather than warning about each unverifiable packet.
$Sereal::ChecksumPolicy = 'ignore';

my $report;
GetOptions( 'report=s' => \$report ) or die "Usage: $0 [--report FILE]\n";
die "Unexpected arguments: @ARGV\n" if @ARGV;
$report = File::Spec->rel2abs($report) if defined $report;
my $root = abs_path("$FindBin::Bin/..");
chdir "$root/Decoder" or die "Cannot enter Decoder: $!";
require Sereal::TestSet;
require Data::Dumper;

my $corpus  = "$root/shared/t/data/packet_corpus";
my $encoder = Sereal::Encoder->new( { canonical_refs  => 1, sort_keys => 1 } );
my $decoder = Sereal::Decoder->new( { no_thaw_objects => 1 } );
my ( %seen, %counts, @failures, @rejected );
my ( $named, $trailing ) = ( 0, 0 );
my $current_packet;

require Sereal::BulkTest;
my %generated;
my $bulk_index = 0;
Sereal::BulkTest::read_files(
    sub {
        my ($value) = @_;
        for my $version ( 1 .. 7 ) {
            for my $compress ( 0, ( $version >= 4 ? 3 : 1 ) ) {
                my $producer = Sereal::Encoder->new( {
                    protocol_version => $version,
                    compress         => $compress, compress_threshold => 0
                } );

                # The repeated reference also exercises expansion across chunks.
                $generated{"bulk-v$version-compress$compress"}{$bulk_index} =
                    $producer->encode( [ $value, $value ] );
            }
        }
        ++$bulk_index;
        return 1;
    } );

open my $historical_file, '<', "$root/Decoder/t/195_backcompat.t"
    or die "Cannot read historical packets: $!";
my $historical_text = do { local $/; <$historical_file> };
close $historical_file or die "Cannot close historical packets: $!";
while ( $historical_text =~ /^\s*'([^']+)'\s*=>\s*<<'EOF',\n(.*?)^EOF\s*$/msg ) {
    $generated{historical}{$1} = unpack( 'u*', $2 );
}
die "Historical packet extraction found no fixtures\n"
    unless keys %{ $generated{historical} || {} };

for my $source ( source_names($corpus), sort keys %generated ) {
    print "Corpus source: $source\n";
    my @names =
        exists $generated{$source}
        ? sort keys %{ $generated{$source} }
        : packet_names( $corpus, $source );
    for my $name (@names) {
        ++$named;
        my $packet =
            exists $generated{$source}
            ? $generated{$source}{$name}
            : read_packet( $corpus, $source, $name );
        next if $seen{$packet}++;
        my $label = "$source/$name";
        my $expected;
        unless ( eval { $expected = $decoder->decode($packet); 1 } ) {
            push @rejected, { packet => $label, error => "$@" };
            next;
        }

        # Several decoder fixtures deliberately concatenate documents. The
        # ancillary API takes one document, so exercise its first packet.
        my $consumed = $decoder->bytes_consumed;
        if ( $consumed < length($packet) ) {
            ++$trailing;
            $packet = substr( $packet, 0, $consumed );
        }
        $current_packet = $packet;
        for my $dedupe ( 0, 1 ) {
            check(
                "Merger/dedupe=$dedupe",
                $label,
                sub {
                    my $merger = Sereal::Merger->new( { dedupe_strings => $dedupe } );
                    $merger->append($packet);
                    compare( $decoder->decode( $merger->finish )->[0], $expected );
                } );
        }
        check(
            'Iterator/decode',
            $label,
            sub {
                compare( Sereal::Path::Iterator->new($packet)->decode, $expected );
            } );
        check(
            'Path/root',
            $label,
            sub {
                compare( Sereal::Path->new($packet)->value('$'), $expected );
            } );
        check(
            'Tie/bounded-view',
            $label,
            sub {
                my $view = Sereal::Path::Tie->new( Sereal::Path::Iterator->new($packet) );
                compare_view( $view, $expected, 2 );
            } );
        my $type = reftype($expected) || '';
        if ( $type eq 'ARRAY' ) {
            ++$counts{'Splitter/blessed-array-root'}{inapplicable} if blessed($expected);
            check(
                'Iterator/array-walk',
                $label,
                sub {
                    my $iterator = Sereal::Path::Iterator->new($packet);
                    $iterator->step_in;
                    for my $index ( 0 .. view_array_length($expected) - 1 ) {
                        compare( $iterator->decode_and_next, $expected->[$index] );
                    }
                } );
            check(
                'Path/array-queries',
                $label,
                sub {
                    my $path = Sereal::Path->new($packet);
                    for my $index ( 0 .. view_array_length($expected) - 1 ) {
                        compare( $path->value( '$[' . $index . ']' ), $expected->[$index] );
                    }
                } );

            # Splitter's input contract is an unblessed array document.
            for my $size ( blessed($expected) ? () : ( 1, 1_000_000 ) ) {
                check(
                    "Splitter/chunk=$size",
                    $label,
                    sub {
                        my $splitter =
                            Sereal::Splitter->new( { input => $packet, chunk_size => $size } );
                        my $offset = 0;
                        my $chunks = 0;
                        while ( defined( my $chunk = $splitter->next_chunk ) ) {
                            die "Too many chunks\n" if ++$chunks > @$expected + 1;
                            my $values = $decoder->decode($chunk);
                            die "Chunk is not an array\n"           unless ref($values) eq 'ARRAY';
                            die "Splitter emitted an empty chunk\n" unless @$values;
                            die "Chunk exceeds input length\n" if $offset + @$values > @$expected;

                            # Copying an array slice would erase scalar aliases.
                            # Compare references to the original slots instead.
                            my @got_slots = map { \$values->[$_] } 0 .. $#$values;
                            my @want_slots =
                                map { \$expected->[$_] } $offset .. $offset + @$values - 1;
                            compare( \@got_slots, \@want_slots );
                            $offset += @$values;
                        }
                        die "Elements lost: $offset of " . @$expected . "\n"
                            unless $offset == @$expected;
                    } );
            }
        }
        else {
            ++$counts{'Splitter/non-array-root'}{inapplicable};
        }
    }
}

my $summary = {
    named_packets                => $named, distinct_packets => scalar( keys %seen ),
    documents_with_trailing_data => $trailing,
    checks                       => \%counts, failures => \@failures, decoder_rejected => \@rejected
};
if ( defined $report ) {
    open my $file, '>', $report or die "Cannot write $report: $!";
    print {$file} JSON::PP->new->canonical->pretty->encode($summary)
        or die "Cannot write $report: $!";
    close $file or die "Cannot close $report: $!";
}
print JSON::PP->new->canonical->pretty->encode( {
        %$summary,
        failures => scalar(@failures), decoder_rejected => scalar(@rejected) } );
exit( @failures ? 1 : 0 );

sub compare {
    my ( $got, $want ) = @_;
    my $difference = Sereal::TestSet::_test_deep_cmp( $got, $want );
    die "$difference\n" if $difference;
    die "Canonical graph differs\n" unless $encoder->encode($got) eq $encoder->encode($want);
}

# Tie is a lazy value view, not an identity-preserving decoded graph.
# Bound both depth and fanout, so cycles and highly shared DAGs cannot
# turn the compatibility check into an unbounded materialization.
sub compare_view {
    my ( $got, $want, $depth ) = @_;
    my $type = reftype($want) || '';
    if ( $type eq 'ARRAY' ) {
        my $length = view_array_length($want);
        die "Tied array size differs\n" unless @$got == $length;
        if ($depth) {
            for my $index ( 0 .. ( $length < 4 ? $length - 1 : 3 ) ) {
                compare_view( $got->[$index], $want->[$index], $depth - 1 );
            }
        }
    }
    elsif ( $type eq 'HASH' ) {
        my @keys = sort keys %$want;
        die "Tied hash size differs\n" unless scalar( keys %$got ) == @keys;
        if ($depth) {
            for my $index ( 0 .. ( $#keys < 3 ? $#keys : 3 ) ) {
                my $key = $keys[$index];
                die "Tied hash key missing\n" unless exists $got->{$key};
                compare_view( $got->{$key}, $want->{$key}, $depth - 1 );
            }
        }
    }
    elsif ( $type eq 'SCALAR' || $type eq 'REF' || $type eq 'VSTRING' ) {
        compare_view( $$got, $$want, $depth - 1 ) if $depth;
    }
    else {
        # FETCH copies can change singleton/regexp SV flags on older Perl.
        # Compare visible values here; canonical encoding checks graph
        # identity for fully decoded APIs, which a lazy view does not promise.
        my $got_regexp  = ( reftype( \$got )  || '' ) eq 'REGEXP';
        my $want_regexp = ( reftype( \$want ) || '' ) eq 'REGEXP';
        die "Bare regexp type differs\n" unless $got_regexp == $want_regexp;
        my $difference = Sereal::TestSet::_test_deep_cmp( $got, $want );
        die "$difference\n" if $difference;
    }
}

sub view_array_length {
    my ($value) = @_;

    # The Decoder appends this diagnostic class name; it is not a wire
    # array member and is not exposed by raw Iterator/Path/Tie navigation.
    return @$value - ( ( blessed($value) || '' ) eq 'Sereal::Decoder::THAW_args' ? 1 : 0 );
}

sub check {
    my ( $operation, $label, $code ) = @_;
    ++$counts{$operation}{attempted};
    if ( eval { $code->(); 1 } ) {
        ++$counts{$operation}{passed};
        return;
    }
    my $error = "$@";
    push @failures, {
        operation => $operation, packet => $label, error => $error,
        wire_hex  => unpack( 'H*', $current_packet ) };
    warn "$operation $label: $error";
}
