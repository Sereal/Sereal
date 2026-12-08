-module(refp_sharing_test).
-include_lib("eunit/include/eunit.hrl").

%% A REFP must decode to the same term as its target, not a copy of it.
%% The decoder used to park tracked values in a private env and copy them
%% back for each REFP; those copies are flat, so a document of nested
%% shared references expanded exponentially.

-define(MODES, [[{arrayref_to_list}], [{arrayref_to_list}, {bytes_per_iter, 1}],
                [], [{bytes_per_iter, 1}]]).

-ifdef(SEREAL_MAP_SUPPORT).
hash_a1() -> #{<<"a">> => 1}.
-else.
hash_a1() -> {[{<<"a">>, 1}]}.
-endif.

v3(Body) -> <<16#3d, 16#f3, "rl", 3, 0, Body/binary>>.

%% v3 zlib: uncompressed length, compressed length, zlib stream
v3_zlib(Body) ->
    Z = zlib:compress(Body),
    <<16#3d, 16#f3, "rl", 16#33, 0, (varint(byte_size(Body)))/binary,
      (varint(byte_size(Z)))/binary, Z/binary>>.

varint(N) when N < 128 -> <<N>>;
varint(N) -> <<(N band 127 bor 128), (varint(N bsr 7))/binary>>.

%% [L0, L1, ..., LK]: L0 is a tracked [1, 1] and each later level is a
%% tracked [REFP previous, REFP previous]. Body offsets count from 1.
nested_body(K) ->
    N = varint(K + 1),
    First = 3 + byte_size(N),
    {Levels, _} = lists:foldl(
        fun(_, {Acc, Prev}) ->
            V = varint(Prev),
            {<<Acc/binary, 16#c2, 16#29, V/binary, 16#29, V/binary>>,
             First + byte_size(Acc)}
        end, {<<16#c2, 1, 1>>, First}, lists:seq(1, K)),
    <<16#28, 16#2b, N/binary, Levels/binary>>.

decode(Doc, Opts) ->
    {ok, [R]} = sereal:decode(Doc, Opts),
    R.

%% the elements of a top-level array, whichever way arrays decode
elements(Doc, Opts) ->
    R = decode(Doc, Opts),
    case array:is_array(R) of
        true -> array:to_list(R);
        false -> R
    end.

%% arrays from the array module as lists, for comparing values
plain(T) ->
    case array:is_array(T) of
        true -> [plain(E) || E <- array:to_list(T)];
        false when is_list(T) -> [plain(E) || E <- T];
        false -> T
    end.

nested_logical_value_test_() ->
    L0 = [1, 1], L1 = [L0, L0], L2 = [L1, L1],
    [?_assertEqual([L0, L1, L2], plain(decode(v3(nested_body(2)), Opts))) || Opts <- ?MODES].

%% 112 bytes that describe 2^21 leaves: shared, the result stays tiny
nested_refp_stays_shared_test_() ->
    Doc = v3(nested_body(20)),
    [{lists:flatten(io_lib:format("~p", [Opts])),
      fun() ->
          R = decode(Doc, Opts),
          ?assert(erts_debug:size(R) < 2000)
      end} || Opts <- ?MODES].

%% the logical size is still there for anything that flattens the term
nested_refp_flat_size_test() ->
    R = decode(v3(nested_body(20)), [{arrayref_to_list}]),
    ?assert(erts_debug:size(R) < 200),
    ?assert(erts_debug:flat_size(R) > 1 bsl 23).

%% [A, H, Filler, REFP A, REFP H] with A and H decoded in an earlier NIF
%% call than their REFPs: the filler is longer than one iteration
across_yield_body() ->
    Filler = binary:copy(<<"x">>, 5000),
    <<16#28, 16#2b, 5,
      16#c2, 1, 1,                     % offset 4: tracked [1, 1]
      16#d1, 16#61, $a, 1,             % offset 7: tracked {a => 1}
      16#26, (varint(5000))/binary, Filler/binary,
      16#29, 4, 16#29, 7>>.

across_yield_test_() ->
    Filler = binary:copy(<<"x">>, 5000),
    Want = [[1, 1], hash_a1(), Filler, [1, 1], hash_a1()],
    [?_assertEqual(Want, plain(decode(Doc, Opts)))
     || Doc <- [v3(across_yield_body()), v3_zlib(across_yield_body())],
        Opts <- ?MODES].

across_yield_shares_test_() ->
    [{lists:flatten(io_lib:format("~p", [Opts])),
      fun() ->
          [A, H, _, A2, H2] = elements(v3(nested_shared_after_filler()), Opts),
          ?assertEqual(erts_debug:size([A, H]), erts_debug:size([A, H, A2, H2]) - 4)
      end} || Opts <- ?MODES].

%% as across_yield_body, but the two targets are bigger than their REFPs
%% so that a copy would show in erts_debug:size
nested_shared_after_filler() ->
    Filler = binary:copy(<<"x">>, 5000),
    <<16#28, 16#2b, 5,
      16#c3, 1, 2, 3,                  % offset 4: tracked [1, 2, 3]
      16#d1, 16#61, $a, 1,             % offset 8: tracked {a => 1}
      16#26, (varint(5000))/binary, Filler/binary,
      16#29, 4, 16#29, 8>>.

err(Doc, Opts) ->
    try sereal:decode(Doc, Opts) of
        Ok -> error({unexpected, Ok})
    catch
        throw:{error, {_, Msg}} -> Msg
    end.

%% Erlang terms cannot be cyclic: a REFP into its own enclosing value
%% must fail rather than loop
cyclic_refp_test_() ->
    %% [ X ] where X is a tracked ARRAYREF_1 holding REFP X
    Doc = v3(<<16#28, 16#2b, 1, 16#c1, 16#29, 4>>),
    [?_assertEqual('cyclic references cannot be decoded in Erlang', err(Doc, Opts)) || Opts <- ?MODES].

%% What Perl writes for $h = {a => 1}; $h->{self} = $h (canonical, v3)
perl_self_hash_test_() ->
    Doc = v3(<<16#28, 16#aa, 16#02, 16#61, 16#61, 16#01, 16#64, 16#73, 16#65,
               16#6c, 16#66, 16#29, 16#02>>),
    [?_assertEqual('cyclic references cannot be decoded in Erlang', err(Doc, Opts)) || Opts <- ?MODES].

%% $a = [1, {up => $a}]: the REFP is two containers below its target
perl_nested_cycle_test_() ->
    Doc = v3(<<16#28, 16#ab, 16#02, 16#01, 16#28, 16#2a, 16#01, 16#62, 16#75,
               16#70, 16#29, 16#02>>),
    [?_assertEqual('cyclic references cannot be decoded in Erlang', err(Doc, Opts)) || Opts <- ?MODES].

%% [REFP 6, tracked 1]: a forward REFP is a missing target, not a cycle
refp_forward_test_() ->
    Doc = v3(<<16#28, 16#2b, 2, 16#29, 6, 16#81>>),
    [?_assertEqual('failed to find ref', err(Doc, Opts)) || Opts <- ?MODES].

refp_before_first_value_test_() ->
    Doc = v3(<<16#29, 0>>),
    [?_assertEqual('REFP offset points before the first value', err(Doc, Opts)) || Opts <- ?MODES].

refp_to_untracked_offset_test_() ->
    %% [1, REFP 4]: offset 4 holds the 1, which is not tracked
    Doc = v3(<<16#28, 16#2b, 2, 1, 16#29, 4>>),
    [?_assertEqual('failed to find ref', err(Doc, Opts)) || Opts <- ?MODES].
