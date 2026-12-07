-module(sereal).

-export([encode/1, encode/2, decode/1, decode/2,
         prepare_checksum_key/1, prepare_checksum_key/2]).

encode(Data) ->
   encode(Data, []).

encode(Data, Opts) ->
    encoder:serealize(Data, Opts).

decode(Data) ->
   decode(Data, []).

decode(Data, Opts) ->
    decoder:deserealize(Data, Opts).

%% The 16-byte key for {checksum_key, Key}, derived from a secret of any
%% length the same way as Perl, Go and Java.
prepare_checksum_key(Secret) ->
    prepare_checksum_key(Secret, <<>>).

prepare_checksum_key(Secret, OptSecret) ->
    decoder:prepare_checksum_key(Secret, OptSecret).
