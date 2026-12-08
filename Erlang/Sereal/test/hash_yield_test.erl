-module(hash_yield_test).
-include_lib("eunit/include/eunit.hrl").

%% The decoder yields to Erlang every bytes_per_iter bytes. With map
%% support a hash being filled is a map, not a list, and the next NIF call
%% used to reject it with badarg. With the default 4096 bytes that hit any
%% document whose hash tag happened to cross the yield point.

-ifdef(SEREAL_MAP_SUPPORT).

big_map() ->
    maps:from_list([{integer_to_binary(N), binary:copy(<<"v">>, 300)} || N <- lists:seq(1, 40)]).

hash_across_yield_test_() ->
    Cases = [#{<<"a">> => 1},
             #{<<"a">> => #{<<"b">> => #{<<"c">> => [1, 2]}}},
             big_map(),
             %% every byte a hash tag, so one lands on each yield point
             lists:duplicate(5000, #{})],
    [?_assertEqual({ok, [M]}, sereal:decode(sereal:encode(M), Opts))
     || M <- Cases,
        Opts <- [[{arrayref_to_list}], [{arrayref_to_list}, {bytes_per_iter, 1}]]].

-endif.
