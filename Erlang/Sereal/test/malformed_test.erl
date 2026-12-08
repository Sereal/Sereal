-module(malformed_test).
-include_lib("eunit/include/eunit.hrl").

%% Malformed documents must fail with an error, not hang or crash the VM.

err(Hex) -> {error, {_, Msg}} = (catch sereal:decode(binary:decode_hex(Hex))), Msg.

copy_test_() ->
    [%% COPY may only repeat a string: [x, COPY 1] names the array holding it
     ?_assertEqual('COPY target is not a string', err(<<"3df3726c03004261782f01">>)),
     %% [7, COPY 2] names the integer
     ?_assertEqual('COPY target is not a string', err(<<"3df3726c030042072f02">>)),
     %% [[7], COPY 2] names an inner array
     ?_assertEqual('COPY target is not a string', err(<<"3df3726c030042410" "72f02">>)),
     %% ["ab", COPY 2] is fine
     ?_assertEqual({ok, [[<<"ab">>, <<"ab">>]]},
                   sereal:decode(binary:decode_hex(<<"3df3726c0300426261622f02">>), [{arrayref_to_list}])),
     %% ALIAS names a tracked value, as REFP does: ["ab", [COPY 2], ALIAS 5]
     %% names an array that was never tracked
     ?_assertEqual('ALIAS target is not a tracked value', err(<<"3df3726c03004362616241" "2f022e05">>)),
     %% ["k", tracked [COPY 2], ALIAS 4]: the aliased array holds a COPY,
     %% which used to count as a COPY inside a COPY
     ?_assertEqual({ok, [[<<"k">>, [<<"k">>], [<<"k">>]]]},
                   sereal:decode(binary:decode_hex(<<"3df3726c030043616bc12f022e04">>), [{arrayref_to_list}])),
     %% [tracked 7, ALIAS 2]
     ?_assertEqual({ok, [[7, 7]]},
                   sereal:decode(binary:decode_hex(<<"3df3726c030042872e02">>), [{arrayref_to_list}])),
     %% ALIAS to the array that holds it: a cycle
     ?_assertEqual('cyclic references cannot be decoded in Erlang', err(<<"3df3726c0300c12e01">>)),
     %% COPY pointing at itself
     ?_assertEqual('COPY offset out of range', err(<<"3df3726c03002f01">>)),
     %% COPY offset 0 points into the header, before the first value
     ?_assertEqual('COPY offset out of range', err(<<"3df3726c03002f00">>)),
     %% found by fuzzing: a mutated Perl v2 Snappy document that used to spin
     ?_assertMatch(_, err(<<"3D73726C2200DB01EC02405865616761696E28AB28666974656D20310907E4320907003309070034090700350907003609070037090700380907043967093F00300D0800310D0800320D0800330D0800340D0800350D0800360D0800370D0800380D080D5000320D5000320D5000320D5000320D5000320D5000320D5000320D5000320D5000320D5000320D5000330D5000330D5000330D5000330D5000330D5000330D5000330D5000330D5000330D5000330D50B0343061732702CEBB6166220000003F636E65672185016175256174016362696721FFC7AFA025646C6973742909">>))].

truncation_test_() ->
    [?_assertEqual('String overruns the document', err(<<"3df3726c0300260a6162">>)),
     ?_assertEqual('SHORT_BINARY overruns the document', err(<<"3df3726c030065616263">>)),
     ?_assertEqual('Truncated or overlong varint', err(<<"3df3726c030020ff">>)),
     ?_assertEqual('ARRAY count exceeds the document', err(<<"3df3726c03002bffffffff0f01">>)),
     ?_assertEqual('HASH count exceeds the document', err(<<"3df3726c03002a0501">>)),
     ?_assertEqual('Sereal header suffix overruns the document', err(<<"3df3726c03ff0101">>)),
     %% zlib claiming a 4 GiB body from a few bytes
     ?_assertEqual('Invalid zlib lengths in Sereal header', err(<<"3df3726c330080808080100500">>)),
     ?_assertEqual('Invalid Snappy header in Snappy-compressed Sereal packet',
                   err(<<"3df3726c230005ffffffff0f00">>))].

%% A Snappy-compressed v1 document whose COPY offset points into its
%% header: v1 offsets count from the document start, so this one landed
%% before the decompressed buffer and could crash the VM, whatever the
%% header suffix length or bytes_per_iter (found by Fable)
v1_copy_into_header_test_() ->
    [?_assertMatch({error, {_, 'COPY offset out of range'}},
                   catch sereal:decode(<<"=srl", 16#21, N, (binary:copy(<<"a">>, N))/binary, 4, 2, 4, 16#2f, 0>>, Opts))
     || N <- [0, 8, 64, 120], Opts <- [[], [{bytes_per_iter, 0}], [{bytes_per_iter, 1}]]].

%% the state stack grew 64 entries at a time, so a large array took time
%% quadratic in its length, all of it on one scheduler without yielding
big_array_test_() ->
    {timeout, 20, fun() ->
        N = 1000000,
        Doc = <<16#3d, 16#f3, 16#72, 16#6c, 3, 0, 16#28, 16#2b,
                16#c0, 16#84, 16#3d, (binary:copy(<<1>>, N))/binary>>,
        {T, {ok, [L]}} = timer:tc(fun() -> sereal:decode(Doc, [{arrayref_to_list}]) end),
        ?assertEqual(N, length(L)),
        ?assert(T < 5000000)
    end}.
