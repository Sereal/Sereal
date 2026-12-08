-module(encoder_fix_test).
-include_lib("eunit/include/eunit.hrl").

rt(V) -> rt(V, []).
rt(V, Opts) -> sereal:decode(sereal:encode(V, Opts), [{arrayref_to_list}]).

empty_map_test() ->
    ?assertEqual(<<"3DF3726C030050">>, binary:encode_hex(sereal:encode(#{}))),
    ?assertMatch({ok, [#{}]}, rt(#{})).

atom_with_nul_test() ->
    ?assertEqual({ok, [<<"a", 0, "b">>]}, rt('a\0b')).

%% incompressible input used to overrun buffers sized to the input
incompressible_test_() ->
    R = crypto:strong_rand_bytes(200000),
    [?_assertEqual({ok, [R]}, rt(R, [O])) || O <- [{zlib, 9}, {snappy}, {zlib, 0}]].

%% the encoder's scratch buffer was one static array shared by every
%% scheduler thread
concurrent_test() ->
    Self = self(),
    Values = [{N, [N, lists:seq(1, N rem 50), list_to_binary(integer_to_list(N * 7919)),
                   -N * 1000000000000, #{<<"k">> => N}]} || N <- lists:seq(1, 64)],
    [spawn_link(fun() ->
         Ok = lists:all(fun(_) -> rt(V) =:= {ok, [V]} end, lists:seq(1, 300)),
         Self ! {N, Ok}
     end) || {N, V} <- Values],
    Results = [receive {N, Ok} -> Ok end || {N, _} <- Values],
    ?assert(lists:all(fun(X) -> X end, Results)).

%% the encoder measured its timeslice by the whole document, so once the
%% output passed bytes_per_iteration (4096) every call yielded before
%% encoding anything and the encode never finished
large_document_test_() ->
    {timeout, 60,
     [?_assertEqual({ok, [V]}, rt(V))
      || V <- [lists:seq(1, 1500), lists:seq(1, 200000),
               [binary:copy(<<"x">>, 100) || _ <- lists:seq(1, 5000)]]]}.

%% Perl only accepts string hash keys, so map keys are written as strings,
%% the way Perl would stringify them
string_keys_test_() ->
    H = fun(V) -> binary:encode_hex(sereal:encode(V)) end,
    [?_assertEqual(<<"3DF3726C030051613102">>, H(#{1 => 2})),
     ?_assertEqual(<<"3DF3726C030051622D3503">>, H(#{-5 => 3})),
     ?_assertEqual(<<"3DF3726C030051637573650C">>, H(#{use => 12})),
     ?_assertEqual(<<"3DF3726C03005164747275650C">>, H(#{true => 12})),
     ?_assertEqual(<<"3DF3726C030051613102">>, H({[{1, 2}]})),
     ?_assertMatch({ok, [#{<<"1">> := 2}]}, rt(#{1 => 2})),
     ?_assertThrow({error, 'Map key must be a binary, a Latin-1 atom or a 64-bit integer', _},
                   sereal:encode(#{{a} => 1})),
     ?_assertThrow({error, 'Map key must be a binary, a Latin-1 atom or a 64-bit integer', _},
                   sereal:encode(#{1.5 => 1})),
     ?_assertThrow({error, 'Map key must be a binary, a Latin-1 atom or a 64-bit integer', _},
                   sereal:encode(#{(1 bsl 64) => 1})),
     %% keys that become the same string would lose a value
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode(#{1 => 2, <<"1">> => 3})),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode(#{foo => 2, <<"foo">> => 3})),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode(#{1 => 2, '1' => 3})),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode({[{<<"a">>, 1}, {<<"a">>, 2}]})),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode({[{a, 1}, {<<"a">>, 2}]})),
     ?_assertMatch({ok, [#{<<"1">> := 2, <<"2">> := 3}]}, rt(#{1 => 2, <<"2">> => 3})),
     ?_assertThrow({error, 'Wrongly formatted key-value pair', _},
                   sereal:encode({[{1, 2, 3}]}))].

%% a failed encode used to keep its 4 KB output buffer forever
failed_encode_leak_test_() ->
    {timeout, 60, fun() ->
        Bad = [binary:copy(<<"x">>, 3000), self()],
        Fail = fun() -> try sereal:encode(Bad) catch _:_ -> ok end end,
        Fail(),
        erlang:garbage_collect(),
        Before = erlang:memory(binary),
        [Fail() || _ <- lists:seq(1, 20000)],
        [try sereal:encode(1, [{bogus}]) catch _:_ -> ok end || _ <- lists:seq(1, 20000)],
        erlang:garbage_collect(),
        Grown = erlang:memory(binary) - Before,
        ?assert(Grown < 8 * 1024 * 1024)
    end}.

%% With utf8_binaries a valid UTF-8 key is written as text and any other as
%% Latin-1 bytes, so keys clash when Perl would see the same characters
utf8_key_test_() ->
    U = [{utf8_binaries}],
    AtomCA9 = list_to_atom([195, 169]),     % two characters, 'Ã©'
    AtomE9 = list_to_atom([233]),           % one character, 'é'
    H = fun(V, O) -> binary:encode_hex(sereal:encode(V, O)) end,
    [?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode(#{<<233>> => 1, <<195, 169>> => 2}, U)),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode(#{AtomE9 => 1, <<195, 169>> => 2}, U)),
     ?_assertThrow({error, 'Map keys clash once written as strings', _},
                   sereal:encode({[{<<233>>, 1}, {<<195, 169>>, 2}]}, U)),
     %% without the option both are bytes, and different keys
     ?_assertMatch(<<_/binary>>, sereal:encode(#{<<233>> => 1, <<195, 169>> => 2})),
     %% an atom key keeps its characters: 'Ã©' is written as two characters
     ?_assertEqual(<<"3DF3726C0300512704C383C2A901">>, H(#{AtomCA9 => 1}, U)),
     ?_assertEqual(<<"3DF3726C0300512702C3A901">>, H(#{AtomE9 => 1}, U)),
     ?_assertEqual(<<"3DF3726C03005162C3A901">>, H(#{AtomCA9 => 1}, []))].

%% an empty option tuple was read past its end
empty_option_test_() ->
    Doc = sereal:encode(1),
    [?_assertThrow({error, _, {}}, sereal:encode(1, [{}])),
     ?_assertNotMatch({ok, _}, catch sereal:decode(Doc, [{}]))].
