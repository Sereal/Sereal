-module(decoder).

-export([deserealize/2, prepare_checksum_key/2]).

-define(NOT_LOADED, not_loaded(?LINE)).

-on_load(init/0).

init() ->
    erlang:load_nif(filename:join(priv_dir(), ?MODULE), 0).

%% The sereal application's priv directory when the NIF was built there
%% (Mix, rebar3), otherwise decoder/priv next to ebin (the rebar2 port_specs).
priv_dir() ->
    AppPriv = case code:priv_dir(sereal) of
        {error, _} -> none;
        Dir -> Dir
    end,
    case AppPriv =/= none andalso filelib:wildcard("decoder.*", AppPriv) =/= [] of
        true ->
            AppPriv;
        false ->
            EbinDir = filename:dirname(code:which(?MODULE)),
            filename:join(filename:dirname(EbinDir), "decoder/priv")
    end.

deserealize(Data, Opts) when is_binary(Data), is_list(Opts) ->
    case nif_decoder_init(Data, Opts) of
        {error, _} = Error ->
            throw(Error);
        Init ->
            %% Warn only once the header and any checksum envelope have
            %% parsed, as Perl does, so a malformed document only errors.
            warn_unauthenticated(Data, Opts),
            decode_start(Data, Init)
    end.

decode_start(Data, Init) ->
    case Init of
        {partial, Decoder, Objs, Curr} ->
            decode_loop(Data, Decoder, Objs, Curr);

	%% Special case: the iteration only decompressed the payload and
	%% returns the new uncompressed data. Let's use this and re-iterate
        {partial, Decoder, Objs, Curr, NewData} ->
            decode_loop(NewData, Decoder, Objs, Curr);
    
    % when c_code ask to create module-based data structures, currently on for arrays module
        {convert, NewDecoder, NewObjs, NewCurr} -> 
            A = array:from_list(lists:reverse(NewCurr)),
            [ Head | NewObjs2 ] = NewObjs,
            NewCurr2 = [A | Head],
            decode_loop(Data, NewDecoder, NewObjs2, NewCurr2);

        ESereal ->
            ESereal
    end.

decode_loop(Data, Decoder, Objs, Curr) ->
    case nif_decoder_iterate(Data, Decoder, Objs, Curr) of
        {error, _} = Error ->
            throw(Error);

        {partial, NewDecoder, NewObjs, NewCurr} ->
            decode_loop(Data, NewDecoder, NewObjs, NewCurr);

	%% Special case: the iteration only decompressed the payload and
	%% returns the new uncompressed data. Let's use this and re-iterate
        {partial, NewDecoder, NewObjs, NewCurr, NewData} ->
            decode_loop(NewData, NewDecoder, NewObjs, NewCurr);
        
    % when c_code asks to create module-based data structures, currently used only for arrays module
        {convert, NewDecoder, NewObjs, NewCurr} -> 
            A = array:from_list(lists:reverse(NewCurr)),
            [ Head | NewObjs2 ] = NewObjs,
            NewCurr2 = [A | Head],
            decode_loop(Data, NewDecoder, NewObjs2, NewCurr2);

        ESereal ->
            ESereal
    end.

%% A 16-byte checksum key derived from arbitrary secrets, as Perl's
%% prepare_checksum_key, Go's PrepareChecksumKey and Java's prepareKey do.
prepare_checksum_key(Key, OptKey) ->
    nif_prepare_checksum_key(Key, OptKey).

%% The spec asks for a warning when a protected document (types 8-12,
%% protocol 6+) is decoded without verifying it.
warn_unauthenticated(<<_:4/binary, VT, _/binary>>, Opts) when VT band 16#80 =/= 0, VT band 15 >= 6 ->
    Policy = normalize_policy(proplists:get_value(checksum_policy, Opts, verify_if_available)),
    HasKey = lists:keymember(checksum_key, 1, Opts),
    if
        Policy =:= "ignore_warn" ->
            logger:warning("Ignoring Sereal checksum authentication by request");
        Policy =:= "verify_if_available", not HasKey ->
            logger:warning("Decoding checksummed Sereal document without authentication: "
                           "no checksum_key is configured");
        true ->
            ok
    end;
warn_unauthenticated(_, _) ->
    ok.

%% policy names may use hyphens or underscores, as the NIF accepts
normalize_policy(P) when is_atom(P) ->
    [case C of $- -> $_; _ -> C end || C <- atom_to_list(P)];
normalize_policy(_) ->
    "".

not_loaded(Line) ->
    erlang:nif_error({not_loaded, [{module, ?MODULE}, {line, Line}]}).

nif_decoder_init(_, _) ->
    ?NOT_LOADED.

nif_prepare_checksum_key(_, _) ->
    ?NOT_LOADED.

nif_decoder_iterate(_, _, _, _) ->
    ?NOT_LOADED.
