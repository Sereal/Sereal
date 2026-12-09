#!perl
use strict;
use warnings;
use File::Spec;
use lib File::Spec->catdir(qw(t lib));

BEGIN { lib->import('lib') if !-d 't' }

use Test::More;
use Sereal::TestSet qw(Header short_string varint);
use Sereal::Decoder;
use Sereal::Decoder::Constants qw(:all);

# The decoder keeps one slot per class, holding its stash and the objects
# to bless into it, in an array that grows as classes appear. Decoding an
# object can add classes and move that array, and clearing the decoder
# frees it after a document with many classes. These packets exercise
# both without needing an Encoder.

my $dec = Sereal::Decoder->new;

# A chain of objects, each of a new class and holding the next, so the slot
# array grows while outer objects are still being decoded. Then an OBJECTV
# for every class, which looks each slot up again afterwards.
{
    my $n    = 40;
    my $body = chr( SRL_HDR_ARRAYREF + 2 );
    my @class_ofs;
    for my $i ( 0 .. $n - 1 ) {
        $body .= chr(SRL_HDR_OBJECT);
        push @class_ofs, length($body) + 1;
        $body .= short_string("SlotChain$i") . chr( SRL_HDR_ARRAYREF + 1 );
    }
    $body .= chr(SRL_HDR_UNDEF);
    $body .= chr(SRL_HDR_REFN) . chr(SRL_HDR_ARRAY) . varint($n);
    $body .= chr(SRL_HDR_OBJECTV) . varint( $class_ofs[$_] ) . chr( SRL_HDR_ARRAYREF + 0 )
        for 0 .. $n - 1;

    my $out = eval { $dec->decode( Header(4) . $body ) };
    is( $@, '', 'nested classes that grow the slot array decode cleanly' );

    my ( @chain_bad, @objectv_bad );
    my $node = $out->[0];
    for my $i ( 0 .. $n - 1 ) {
        push @chain_bad, $i unless ref($node) eq "SlotChain$i";
        $node = $node->[0];
    }
    for my $i ( 0 .. $n - 1 ) {
        push @objectv_bad, $i unless ref( $out->[1][$i] ) eq "SlotChain$i";
    }
    is( "@chain_bad",   '', 'each nested object is blessed into its own class' );
    is( "@objectv_bad", '', 'each OBJECTV finds its class after the slots moved' );
}

# More classes than the decoder keeps slot space for between documents,
# then a small document on the same decoder, then the large one again.
{
    my $n    = 2000;
    my $body = chr(SRL_HDR_REFN) . chr(SRL_HDR_ARRAY) . varint($n);
    $body .= chr(SRL_HDR_OBJECT) . short_string("SlotMany$_") . chr( SRL_HDR_ARRAYREF + 0 )
        for 0 .. $n - 1;
    my $many = Header(4) . $body;
    my $small =
        Header(4) . chr(SRL_HDR_OBJECT) . short_string('SlotSmall') . chr( SRL_HDR_ARRAYREF + 0 );

    for my $round ( 1, 2 ) {
        my $out = eval { $dec->decode($many) };
        is( $@, '', "document with $n classes decodes cleanly, round $round" );
        my @bad = grep { ref( $out->[$_] ) ne "SlotMany$_" } 0 .. $n - 1;
        is( scalar(@bad), 0, "all $n objects blessed into their classes, round $round" );

        my $obj = eval { $dec->decode($small) };
        is( $@,        '',          "small document after it decodes cleanly, round $round" );
        is( ref($obj), 'SlotSmall', "small document's object is blessed, round $round" );
    }
}

done_testing;
