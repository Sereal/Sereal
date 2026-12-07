-module(integer_range_test).
-include_lib("eunit/include/eunit.hrl").

%% Integers past 32 bits, INT64_MIN and the unsigned 64-bit range must
%% survive a round trip; the encoder once zigzagged through C abs().
round_trip_test_() ->
    [?_assertEqual({ok, [N]}, sereal:decode(sereal:encode(N)))
     || N <- [-1, -16, -17, -2147483648, -2147483649, -5000000000,
              -9223372036854775807, -9223372036854775808,
              0, 15, 16, 4294967296, 9223372036854775807,
              9223372036854775808, 18446744073709551615]].

%% bytes as Perl's Sereal::Encoder 7.011 writes them
wire_test_() ->
    [?_assertEqual(Hex, binary:encode_hex(sereal:encode(N)))
     || {N, Hex} <- [{-5000000000, <<"3DF3726C030021FFC7AFA025">>},
                     {-9223372036854775808, <<"3DF3726C030021FFFFFFFFFFFFFFFFFF01">>},
                     {18446744073709551615, <<"3DF3726C030020FFFFFFFFFFFFFFFFFF01">>}]].

%% a positive ZIGZAG (not written by Perl, but valid) decodes as positive
positive_zigzag_test() ->
    ?assertEqual({ok, [5]}, sereal:decode(<<"=", 16#f3, "rl", 3, 0, 16#21, 10>>)).
