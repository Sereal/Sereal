-module(checksum_test).
-include_lib("eunit/include/eunit.hrl").

%% Keyed checksum documents (types 8-12) written by Perl's Sereal::Encoder
%% with checksum_mode v1, v2 and v3 (SipHash-2-4-64, -2-4-128, -3-6-128)
%% and prepare_checksum_key("secret").

-define(KEY_HEX, <<"83182fefa01acd13bd33da94acac43b9">>).
-define(DOCS, [
     {"v1-raw", <<"3df3726c870000088151afc3ffe5b77054282b1563616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162631b">>},
     {"v1-snappy", <<"3df3726ca7000008be189f07bda0214a1391005418282b1563616263fe04002e0400001b">>},
     {"v1-zlib", <<"3df3726cb700000836cd35327214fdd22354a000789cadc3310d00000c023015bb66800455807f0f98e0287891b3f4051ca91f38">>},
     {"v2-raw", <<"3df3726c87000110b7d9b1af8898d8f542031570fe196ce154282b1563616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162631b">>},
     {"v2-snappy", <<"3df3726ca7000110d8096dc715b3787ce54655d82ce3715e1391005418282b1563616263fe04002e0400001b">>},
     {"v2-zlib", <<"3df3726cb7000110eda1e5ec6d6861b4164273080bc2092e2354a000789cadc3310d00000c023015bb66800455807f0f98e0287891b3f4051ca91f38">>},
     {"v3-raw", <<"3df3726c870002100ceab357e560f1c3adb4f5fd7b1f74e654282b1563616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162636361626363616263636162631b">>},
     {"v3-snappy", <<"3df3726ca7000210daa8ceed801f8459f15703a9c90333de1391005418282b1563616263fe04002e0400001b">>},
     {"v3-zlib", <<"3df3726cb7000210f5b9da7ccea1db89b38039a9f2238d7e2354a000789cadc3310d00000c023015bb66800455807f0f98e0287891b3f4051ca91f38">>},
     {"v1-zstd", <<"3df3726cc70000088a53123fde751cc619970028b52ffd205475000040282b15636162631b010039ea8c">>},
     {"v2-zstd", <<"3df3726cc7000110e0db1af5485552bca82fd8541d870af819970028b52ffd205475000040282b15636162631b010039ea8c">>},
     {"v3-zstd", <<"3df3726cc700021060b7a35b5cd65e9535762fe12a9befed19970028b52ffd205475000040282b15636162631b010039ea8c">>}]).
-define(VALUE, [lists:duplicate(20, <<"abc">>) ++ [-5]]).

key() -> binary:decode_hex(?KEY_HEX).
doc(Hex) -> binary:decode_hex(Hex).
-define(NO_KEY, "Decoding checksummed Sereal document without authentication: "
                "no checksum_key is configured").
-define(IGNORING, "Ignoring Sereal checksum authentication by request").

%% dec/2 fails on any logged warning; tests that expect one use dec_warn/2,
%% which returns the result together with the warnings
dec(Bin, Opts) ->
    {Result, []} = dec_warn(Bin, Opts),
    Result.

dec_warn(Bin, Opts) ->
    log_capture:run(fun() -> catch sereal:decode(Bin, [{arrayref_to_list} | Opts]) end).

prepare_key_matches_perl_test() ->
    ?assertEqual(key(), sereal:prepare_checksum_key(<<"secret">>)).

verified_test_() ->
    [{Name, ?_assertEqual({ok, ?VALUE}, dec(doc(Hex), [{checksum_key, key()}, {checksum_policy, die}]))}
     || {Name, Hex} <- ?DOCS].

wrong_key_test_() ->
    Wrong = sereal:prepare_checksum_key(<<"other">>),
    [{Name, ?_assertMatch({error, {_, 'Sereal packet checksum verification failed'}},
                          dec(doc(Hex), [{checksum_key, Wrong}]))}
     || {Name, Hex} <- ?DOCS].

tampered_test_() ->
    %% flip the last byte of each document
    [{Name, ?_assertMatch({error, {_, 'Sereal packet checksum verification failed'}},
                          dec(flip_last(doc(Hex)), [{checksum_key, key()}]))}
     || {Name, Hex} <- ?DOCS].

flip_last(B) ->
    N = byte_size(B) - 1,
    <<Head:N/binary, Last>> = B,
    <<Head/binary, (Last bxor 1)>>.

policy_test_() ->
    {_, Raw} = hd(?DOCS),
    Plain = sereal:encode([1]),
    [%% default policy: decode without a key, with a logged warning
     ?_assertEqual({{ok, ?VALUE}, [?NO_KEY]}, dec_warn(doc(Raw), [])),
     ?_assertMatch({error, {_, 'Checksummed Sereal document requires a checksum_key'}},
                   dec(doc(Raw), [{checksum_policy, die}])),
     ?_assertEqual({ok, ?VALUE}, dec(doc(Raw), [{checksum_policy, ignore}])),
     ?_assertMatch({error, {_, 'checksum_policy requires a protected document'}},
                   dec(Plain, [{checksum_key, key()}, {checksum_policy, require_key}])),
     ?_assertEqual({ok, [[1]]}, dec(Plain, [{checksum_key, key()}, {checksum_policy, die}])),
     ?_assertEqual(error, element(1, dec(doc(Raw), [{checksum_key, <<"short">>}]))),
     %% a malformed envelope errors without first warning that it is unverified
     ?_assertMatch({{error, {_, 'Sereal checksum length exceeds the available input'}}, []},
                   dec_warn(binary:decode_hex(<<"3df3726c870001">>), []))].

doc_named(Name) ->
    {_, Hex} = lists:keyfind(Name, 1, ?DOCS),
    doc(Hex).

%% require_v2 and require_v3 also set the weakest checksum mode accepted;
%% require and require_v1 are aliases of require_key
require_mode_test_() ->
    Weaker = 'Sereal checksum mode is weaker than checksum_policy requires',
    [{lists:flatten(io_lib:format("~s with ~p", [Doc, Policy])),
      case Accepted of
          true  -> ?_assertEqual({ok, ?VALUE}, dec(doc_named(Doc), [{checksum_key, key()}, {checksum_policy, Policy}]));
          false -> ?_assertMatch({error, {_, Weaker}}, dec(doc_named(Doc), [{checksum_key, key()}, {checksum_policy, Policy}]))
      end}
     || {Policy, Min} <- [{require, 1}, {require_v1, 1}, {require_key, 1}, {require_v2, 2}, {require_v3, 3}],
        {Doc, Mode} <- [{"v1-raw", 1}, {"v2-zlib", 2}, {"v3-zstd", 3}],
        Accepted <- [Mode >= Min]].

policy_alias_test_() ->
    Plain = sereal:encode([1]),
    K = key(),
    [%% allow_unsigned is die: unprotected documents pass, protected ones must verify
     ?_assertEqual({ok, [[1]]}, dec(Plain, [{checksum_policy, allow_unsigned}])),
     ?_assertMatch({error, {_, 'Checksummed Sereal document requires a checksum_key'}},
                   dec(doc_named("v3-raw"), [{checksum_policy, allow_unsigned}])),
     %% the require family refuses unprotected documents and needs a key
     [?_assertMatch({error, {_, 'checksum_policy requires a protected document'}},
                    dec(Plain, [{checksum_key, K}, {checksum_policy, P}]))
      || P <- [require, require_v1, require_v2, require_v3]],
     [?_assertMatch({error, _}, dec(Plain, [{checksum_policy, P}]))
      || P <- [require, require_v1, require_v2, require_v3]],
     %% Perl's hyphenated spellings
     ?_assertEqual({{ok, ?VALUE}, [?NO_KEY]},
                   dec_warn(doc_named("v1-raw"), [{checksum_policy, 'verify-if-available'}])),
     ?_assertEqual({{ok, ?VALUE}, [?IGNORING]},
                   dec_warn(doc_named("v1-raw"), [{checksum_key, sereal:prepare_checksum_key(<<"x">>)},
                                                  {checksum_policy, 'ignore-warn'}])),
     %% hyphens and underscores are interchangeable in every name
     ?_assertEqual({ok, ?VALUE}, dec(doc_named("v3-raw"), [{checksum_key, K}, {checksum_policy, 'require-v3'}])),
     ?_assertEqual({ok, [[1]]}, dec(Plain, [{checksum_policy, 'allow-unsigned'}])),
     ?_assertEqual(error, element(1, dec(Plain, [{checksum_policy, require_v4}])))].
