-module(refp_test).
-include_lib("eunit/include/eunit.hrl").

%% REFP targets used to live in one global table shared by every decoder,
%% never cleared: a later document could resolve an offset to a value from
%% an earlier one, and concurrent decodes raced on the table.

doc(Body) -> binary:decode_hex(<<"3df3726c0300", Body/binary>>).

%% [X, X]: a tracked one-byte SHORT_BINARY at offset 2, then REFP 2
shared(Char) -> doc(<<"42e1", (binary:encode_hex(<<Char>>))/binary, "2902">>).

refp_resolves_within_its_document_test() ->
    ?assertEqual({ok, [[<<"a">>, <<"a">>]]}, sereal:decode(shared($a), [{arrayref_to_list}])).

no_stale_reference_from_earlier_document_test() ->
    {ok, _} = sereal:decode(shared($a), [{arrayref_to_list}]),
    %% offset 2 is tracked only in the earlier document
    ?assertThrow({error, {_, 'failed to find ref'}},
                 sereal:decode(doc(<<"412902">>), [{arrayref_to_list}])).

concurrent_decoders_test() ->
    Self = self(),
    Chars = lists:seq($a, $z) ++ lists:seq($A, $Z),
    Pids = [spawn_link(fun() ->
                Results = [sereal:decode(shared(C), [{arrayref_to_list}]) || _ <- lists:seq(1, 500)],
                Self ! {self(), C, lists:usort(Results)}
            end) || C <- Chars],
    [receive {Pid, C, Got} -> ?assertEqual([{ok, [[<<C>>, <<C>>]]}], Got) end || Pid <- Pids, C <- [char_of(Pid, Pids, Chars)]].

char_of(Pid, Pids, Chars) ->
    {_, C} = lists:keyfind(Pid, 1, lists:zip(Pids, Chars)),
    C.
