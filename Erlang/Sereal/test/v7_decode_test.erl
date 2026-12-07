-module(v7_decode_test).
-include_lib("eunit/include/eunit.hrl").

%% Protocol v5-v7 documents. Hex strings marked "Perl" are what
%% Sereal::Encoder 7.011 writes; the rest are built by hand.

dec(Hex) -> sereal:decode(binary:decode_hex(Hex), [{arrayref_to_list}]).
ok(Hex) -> {ok, [V]} = dec(Hex), V.
err(Hex) -> {error, {_, Msg}} = (catch dec(Hex)), Msg.

perl_test_() ->
    [?_assertEqual([true, false], ok(<<"3df3726c0500423534">>)),
     ?_assertEqual([-17, -9223372036854775808],
                   ok(<<"3df3726c0700282b023c113c80808080808080808001">>)),
     %% v1.22.333: a UTF-8 v-string becomes its string value
     ?_assertEqual([<<1, 22, 333/utf8>>], ok(<<"3df3726c0700282b013e270976312e32322e333333">>)),
     ?_assertEqual([0.5, 0.1, infinity, neg_infinity],
                   ok(<<"3df3726c0700282b04220000003f239a9999999999b93f220000807f22000080ff">>)),
     %% FREEZE objects, the second naming its class through OBJECTV_FREEZE
     ?_assertEqual([{perl_frozen_object, <<"Pt">>, [[5]]}, {perl_frozen_object, <<"Pt">>, [[6]]}],
                   ok(<<"3df3726c0700282b0232625074282b0141053305282b014106">>)),
     %% v1 offsets count from the document start, also after decompression
     ?_assertEqual(lists:duplicate(41, <<"abc">>),
                   ok(<<"3d73726c21009300a70118282b2963616263fe0400fe04007e0400">>)),
     %% zstd (Perl writes the frame content size Sereal requires)
     ?_assertEqual(lists:duplicate(200, 1),
                   ok(<<"3df3726c4700940028b52ffd20cc5d000020282bc8010100450a1001">>))].

-ifdef(SEREAL_MAP_SUPPORT).
objects_test() ->
    ?assertEqual([{perl_object, <<"Some::Class">>, #{<<"x">> => 1}},
                  {perl_object, <<"Some::Class">>, [2]},
                  {perl_regexp, <<"a.c">>, <<"i">>}],
                 ok(<<"3df3726c0700282b032c6b536f6d653a3a436c617373282a016178012d05282b01022c66526567657870283163612e636169">>)).
-endif.

-define(V7, "3df3726c0700").
-define(DECL, "3e0103010310").   % LONG_DOUBLE declaration: x87 format, 16 bytes

declaration_test_() ->
    [?_assertEqual(1, ok(<<?V7 ?DECL "01">>)),
     ?_assertEqual(<<"Unsupported LONG_DOUBLE declaration">>,
                   atom_to_binary(err(<<?V7 "3e0103017f10" "01">>))),
     ?_assertEqual('Duplicate LONG_DOUBLE declaration', err(<<?V7 ?DECL ?DECL "01">>)),
     ?_assertEqual('Sereal declaration outside the document prefix', err(<<?V7 "42013e0103010310">>)),
     %% COPY may not point into the declaration prefix
     ?_assertEqual('COPY offset out of range', err(<<?V7 ?DECL "4261612f01">>))].

float128_test() ->
    %% binary128 0.5, little endian in v7
    ?assertEqual(0.5, ok(<<?V7 "38" "0000000000000000" "000000000000fe3f">>)).

rejection_test_() ->
    [%% a checksum envelope (type 8) whose tag length runs past the end
     ?_assertEqual('Sereal checksum length exceeds the available input', err(<<"3df3726c870001">>)),
     ?_assertEqual('Unsupported Sereal versions/protocol', err(<<"3df3726c080001">>)),
     ?_assertEqual('YES and NO needs a newer Sereal protocol', err(<<"3df3726c040035">>)),
     ?_assertEqual('NEG_VARINT needs a newer Sereal protocol', err(<<"3df3726c05003c01">>)),
     ?_assertEqual('Invalid NEG_VARINT', err(<<?V7 "3c00">>)),
     ?_assertEqual('Unknown Sereal EXTEND tag', err(<<?V7 "3e02">>)),
     %% these used to spin forever: an error is enough
     ?_assertEqual('Object class name must be a string', err(<<?V7 "2c0101">>))].
