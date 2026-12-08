-module(checksum_writer_test).
-include_lib("eunit/include/eunit.hrl").

%% {checksum_key, K}, {checksum_mode, M} and {zstd, Level} on the writer.
%% The KAT documents below were verified by Perl's Sereal::Decoder with
%% checksum_policy => "die" and prepare_checksum_key("secret").

key() -> sereal:prepare_checksum_key(<<"secret">>).
enc(V, Opts) -> sereal:encode(V, Opts).
dec(B, Opts) -> catch sereal:decode(B, [{arrayref_to_list} | Opts]).

kat_test_() ->
    V = [<<"abc">>, -5],
    [?_assertEqual(<<"3DF3726C86000008D94AF3865BF23C430642636162631B">>,
                   binary:encode_hex(enc(V, [{protocol, 6}, {checksum_key, key()}, {checksum_mode, v1}]))),
     ?_assertEqual(<<"3DF3726C86000110B3503674422D67342C820E4E57E0A5840642636162631B">>,
                   binary:encode_hex(enc(V, [{protocol, 6}, {checksum_key, key()}, {checksum_mode, v2}]))),
     %% v3 is the default mode, as in Perl
     ?_assertEqual(<<"3DF3726C86000210D23178F2B0E41F6D8249AFFF316A2EE00642636162631B">>,
                   binary:encode_hex(enc(V, [{protocol, 6}, {checksum_key, key()}]))),
     ?_assertEqual(<<"3DF3726C47001328B52FFD206755000020282B64010100200544">>,
                   binary:encode_hex(enc(lists:duplicate(100, 1), [{protocol, 7}, {zstd}])))].

round_trip_test_() ->
    V = [lists:duplicate(300, <<"repeat">>), -9223372036854775808, true, <<"λ"/utf8>>],
    [{lists:flatten(io_lib:format("v~p ~p ~p", [P, C, M])),
      ?_assertEqual({ok, [V]},
                    dec(enc(V, [{protocol, P}, {checksum_key, key()}, {checksum_mode, M} | C]),
                        [{checksum_key, key()}, {checksum_policy, die}]))}
     || P <- [6, 7], C <- [[], [{snappy}], [{zlib, 6}], [{zstd}], [{zstd, 19}]], M <- [v1, v2, v3]].

zstd_round_trip_test_() ->
    V = lists:seq(1, 1000),
    [?_assertEqual({ok, [V]}, dec(enc(V, [{protocol, P}, {zstd, L}]), [])) || P <- [4, 5, 6, 7], L <- [1, 3, 22]].

wrong_key_test() ->
    B = enc([1], [{protocol, 7}, {checksum_key, key()}]),
    ?assertMatch({error, {_, 'Sereal packet checksum verification failed'}},
                 dec(B, [{checksum_key, sereal:prepare_checksum_key(<<"other">>)}])).

option_errors_test_() ->
    K = key(),
    [?_assertMatch({error, 'Zstd needs {protocol, 4} or later'}, catch enc(1, [{zstd}])),
     ?_assertMatch({error, 'Checksums need {protocol, 6} or later'}, catch enc(1, [{checksum_key, K}])),
     ?_assertMatch({error, 'checksum_mode needs a checksum_key'}, catch enc(1, [{protocol, 7}, {checksum_mode, v1}])),
     ?_assertMatch({error, 'Choose only one of zlib, snappy and zstd'}, catch enc(1, [{protocol, 7}, {zstd}, {snappy}])),
     ?_assertMatch({error, _}, catch enc(1, [{protocol, 7}, {zstd, 0}])),
     ?_assertMatch({error, _}, catch enc(1, [{protocol, 7}, {checksum_key, <<"short">>}])),
     ?_assertMatch({error, _}, catch enc(1, [{protocol, 7}, {checksum_key, K}, {checksum_mode, v4}]))].
