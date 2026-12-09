#!perl
use strict;
use warnings;
use File::Spec;
use lib File::Spec->catdir(qw(t lib));

BEGIN { lib->import('lib') if !-d 't' }

use Test::More;
use Sereal::Decoder;

# A COPY whose target is an OBJECT tag used to re-read the class name at
# the same offset, registering the class a second time and losing the
# objects already queued against it. COPY may only repeat a string, so
# such a COPY is now refused outright.

my $dec = Sereal::Decoder->new;

for my $case (

    # [ OBJECT "Foo" REFN ARRAY(0), COPY(4) ] - offset 4 is the OBJECT tag
    [ 'COPY of an OBJECT tag', '3df3726c0300282b022c63466f6f282b002f04' ],

    # [ OBJECT "Foo" REFN ARRAY(0), COPY(4), OBJECTV(5) REFN ARRAY(0) ]
    [
        'COPY of an OBJECT tag before an OBJECTV',
        '3df3726c0300282b032c63466f6f282b002f042d05282b00'
    ],
    )
{
    my ( $name, $hex ) = @$case;
    eval { $dec->decode( pack 'H*', $hex ); 1 };
    like( $@, qr/COPY target 4 is not a string/, "$name is rejected" );
}

done_testing;
