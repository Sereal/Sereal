-module(writer_test).
-include_lib("eunit/include/eunit.hrl").

%% {protocol, N} and {utf8_binaries}: what the encoder writes, checked as
%% bytes and by decoding it again.

hex(V, Opts) -> binary:encode_hex(sereal:encode(V, Opts)).

header_test_() ->
    [?_assertEqual(<<"3DF3726C0300">>, binary:part(hex(1, []), 0, 12)),
     ?_assertEqual(<<"3DF3726C0700">>, binary:part(hex(1, [{protocol, 7}]), 0, 12)),
     ?_assertEqual(<<"3DF3726C3700">>, binary:part(hex(1, [{protocol, 7}, {zlib, 6}]), 0, 12)),
     ?_assertMatch({error, _}, catch sereal:encode(1, [{protocol, 2}])),
     ?_assertMatch({error, _}, catch sereal:encode(1, [{protocol, 8}]))].

tags_test_() ->
    [%% negative integers: ZIGZAG before v6, NEG_VARINT (magnitude) from v6
     ?_assertEqual(<<"3DF3726C03002121">>, hex(-17, [])),
     ?_assertEqual(<<"3DF3726C06003C11">>, hex(-17, [{protocol, 6}])),
     ?_assertEqual(<<"3DF3726C07003C80808080808080808001">>, hex(-9223372036854775808, [{protocol, 7}])),
     %% booleans: TRUE/FALSE before v5, YES/NO from v5
     ?_assertEqual(<<"3DF3726C04003B">>, hex(true, [{protocol, 4}])),
     ?_assertEqual(<<"3DF3726C050035">>, hex(true, [{protocol, 5}])),
     ?_assertEqual(<<"3DF3726C050034">>, hex(false, [{protocol, 5}])),
     %% v7 doubles are little endian
     ?_assertEqual(<<"3DF3726C0700230000000000000AC0">>, hex(-3.25, [{protocol, 7}]))].

utf8_binaries_test_() ->
    [%% UTF-8 text with a non-ASCII character becomes STR_UTF8
     ?_assertEqual(<<"3DF3726C03002702C3A9">>, hex(<<"é"/utf8>>, [{utf8_binaries}])),
     %% ASCII, invalid UTF-8 and encoded surrogates stay BINARY
     ?_assertEqual(<<"3DF3726C030061">>, binary:part(hex(<<"a">>, [{utf8_binaries}]), 0, 14)),
     ?_assertEqual(<<"3DF3726C030061E9">>, hex(<<"é">>, [{utf8_binaries}])),
     ?_assertEqual(<<"3DF3726C030063EDA080">>, hex(<<237, 160, 128>>, [{utf8_binaries}])),
     %% without the option every binary is BINARY
     ?_assertEqual(<<"3DF3726C030062C3A9">>, hex(<<"é"/utf8>>, []))].

round_trip_test_() ->
    V = [-1, -17, -5000000000, -9223372036854775808, 18446744073709551615,
         true, false, 0.1, -3.25, <<"λé"/utf8>>, <<255, 0>>, [1, [2]]],
    [?_assertEqual({ok, [V]}, sereal:decode(sereal:encode(V, [{protocol, P}, {utf8_binaries} | C]),
                                            [{arrayref_to_list}]))
     || P <- [3, 4, 5, 6, 7], C <- [[], [{zlib, 6}], [{snappy}]]].
