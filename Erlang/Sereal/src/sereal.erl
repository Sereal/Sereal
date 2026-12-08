-module(sereal).

-export([encode/1, encode/2, decode/1, decode/2,
         prepare_checksum_key/1, prepare_checksum_key/2]).

encode(Data) ->
   encode(Data, []).

encode(Data, Opts) ->
    encoder:serealize(Data, Opts).

decode(Data) ->
   decode(Data, []).

%% Shared references (REFP, ALIAS) decode to one shared term. Sending the
%% result to another process, ETS or term_to_binary copies it flat, as OTP
%% does for any term, and can make it far larger; see ../SECURITY.md.
decode(Data, Opts) ->
    decoder:deserealize(Data, Opts).

%% The 16-byte key for {checksum_key, Key}, derived from a secret of any
%% length the same way as Perl, Go and Java.
prepare_checksum_key(Secret) ->
    prepare_checksum_key(Secret, <<>>).

prepare_checksum_key(Secret, OptSecret) ->
    decoder:prepare_checksum_key(Secret, OptSecret).
