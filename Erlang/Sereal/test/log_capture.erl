-module(log_capture).

%% Runs a fun with the default logger handler silenced and returns what it
%% logged, so tests assert the warnings a decode emits instead of printing
%% them in the test output.

-export([run/1, log/2]).

run(F) ->
    Default = case logger:get_handler_config(default) of
                  {ok, #{level := L}} ->
                      ok = logger:set_handler_config(default, level, none),
                      L;
                  _ ->
                      undefined
              end,
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{pid => self()}}),
    try
        Result = F(),
        {Result, collect()}
    after
        _ = logger:remove_handler(?MODULE),
        Default =/= undefined andalso logger:set_handler_config(default, level, Default)
    end.

%% logger calls handlers in the logging process, so events from F arrive
%% before run/1 collects them; other processes' events are ignored.
log(#{msg := Msg, meta := #{pid := Pid}}, #{config := #{pid := Pid}}) ->
    Pid ! {?MODULE, text(Msg)};
log(_, _) ->
    ok.

text({string, S}) -> unicode:characters_to_list(S);
text({report, R}) -> lists:flatten(io_lib:format("~p", [R]));
text({Format, Args}) -> lists:flatten(io_lib:format(Format, Args)).

collect() ->
    receive
        {?MODULE, Text} -> [Text | collect()]
    after 0 ->
        []
    end.
