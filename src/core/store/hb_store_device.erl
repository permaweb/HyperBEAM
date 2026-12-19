%%% @doc A store implementation that wraps an AO-Core device. Each call to the
%%% store is forwarded to the key of the device with the same name: `read',
%%% `write', `list', `match', `reset', or `flush'. The device is called with
%%% the store message as its base, the request of the store call, and the
%%% node's options. It returns the same results as a store module does.
%%%
%%% Expects a store message of the following form:
%%%      /device: The device to forward the store's calls to.
%%%      /trusted: Whether to return the device's results without checking
%%%                them (default: `false').
%%%      /scope: The scope of the store (default: `remote').
%%%
%%% The store message may contain any other keys that the device needs.
%%%
%%% A store that is not `trusted' only reads IDs. The device returns the
%%% message or the binary with the ID, and the store checks that the value has
%%% that ID before returning it. Every other read, list, and match returns
%%% `{error, not_found}', because the node has nothing to check the device's
%%% result against.
-module(hb_store_device).
-export([start/3, stop/3, scope/1]).
-export([read/3, list/3, match/3]).
-export([write/3, reset/3, flush/3]).
-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

%% @doc Start and stop the store without calling the device. `hb_store' makes
%% these calls without the node's options, which the node may need in order to
%% load the device.
start(_Store, _Req, _Opts) -> ok.
stop(_Store, _Req, _Opts) -> ok.

%% @doc Return the scope of the store: Use the `scope' configuration if present,
%% otherwise default to `remote'.
scope(#{ <<"scope">> := Scope }) -> Scope;
scope(_) -> remote.

%% @doc Read a key from the device. A `trusted' store returns the device's
%% result unchanged. Any other store only reads an ID, and returns the value
%% only if it has that ID.
read(Store = #{ <<"trusted">> := true }, Req, Opts) ->
    call(<<"read">>, Store, Req, Opts);
read(Store, Req = #{ <<"read">> := ID }, Opts) when ?IS_ID(ID) ->
    verify_id(ID, call(<<"read">>, Store, Req, Opts), Opts);
read(_Store, _Req, _Opts) ->
    {error, not_found}.

%% @doc List or match with the device, if the store is `trusted'. Any other
%% store returns not found, as the node cannot check the device's result.
list(Store = #{ <<"trusted">> := true }, Req, Opts) ->
    call(<<"list">>, Store, Req, Opts);
list(_Store, _Req, _Opts) ->
    {error, not_found}.
match(Store = #{ <<"trusted">> := true }, Req, Opts) ->
    call(<<"match">>, Store, Req, Opts);
match(_Store, _Req, _Opts) ->
    {error, not_found}.

%% @doc Forward a write, reset, or flush to the device.
write(Store, Req, Opts) -> call(<<"write">>, Store, Req, Opts).
reset(Store, Req, Opts) -> call(<<"reset">>, Store, Req, Opts).
flush(Store, Req, Opts) -> call(<<"flush">>, Store, Req, Opts).

%% @doc Return the value that the device read for an ID, only if the value has
%% that ID. First, remove the keys of a message that its commitments do not
%% cover, as the ID of a commitment does not cover them. Encode a binary with
%% `hb_cache:encode_value/1', so that the cache reads it back as the same
%% binary. Return errors and failures from the device unchanged. Return not
%% found for any other result, as the node cannot check it.
verify_id(ID, {ok, Value}, Opts) ->
    maybe
        {ok, Committed} ?= hb_message:with_only_committed(Value, Opts),
        true ?=
            hb_store_utils:has_id(Committed, ID, Opts)
                orelse {error, not_found},
        {ok, hb_cache:encode_value(Committed)}
    end;
verify_id(_ID, {error, _} = Error, _Opts) -> Error;
verify_id(_ID, {failure, _} = Failure, _Opts) -> Failure;
verify_id(_ID, _Res, _Opts) -> {error, not_found}.

%% @doc Call the key of the device for a store call, with the store message as
%% the base. Return not found while the node is loading the device: the loader
%% reads through the node's stores, and the device cannot answer a call until
%% it is loaded.
call(Key, Store = #{ <<"device">> := Device }, Req, Opts) ->
    case lists:member(Device, hb_opts:get(<<"resolving-devices">>, [], Opts)) of
        true -> {error, not_found};
        false -> hb_ao:raw(Device, Key, Store, Req, device_opts(Device, Opts))
    end.

%% @doc Return the node's options without the stores of a device in their
%% `store'. The device is called with these options, so that a device that
%% reads the node's stores does not call itself.
device_opts(Device, Opts) ->
    Stores =
        hb_store:filter(
            hb_opts:get(<<"store">>, [], Opts),
            fun(_, #{ <<"store-module">> := ?MODULE, <<"device">> := Other }) ->
                Other =/= Device;
               (_, _) -> true
            end
        ),
    Opts#{ <<"store">> => Stores }.

%%% Tests

%% @doc Return a `trusted' store whose device answers reads, writes, and lists
%% from the `data-store' of its store message.
test_store(DataStore) ->
    #{
        <<"store-module">> => ?MODULE,
        <<"device">> =>
            maps:from_list(
                [
                    {
                        hb_util:bin(Function),
                        fun(#{ <<"data-store">> := Data }, Req, Opts) ->
                            hb_store:Function(Data, Req, Opts)
                        end
                    }
                ||
                    Function <- [read, write, list]
                ]
            ),
        <<"data-store">> => DataStore,
        <<"trusted">> => true
    }.

%% @doc Write a key and a message through a `trusted' store, then read them
%% back from it and from the store that its device writes to.
trusted_test() ->
    DataStore = hb_test_utils:test_store(),
    Store = test_store(DataStore),
    ?assertEqual(ok, hb_store:start(Store)),
    ?assertEqual([Store], hb_store:scope([Store], remote)),
    ok = hb_store:write(Store, #{ <<"group/key">> => <<"value">> }, #{}),
    ?assertEqual({ok, <<"value">>}, hb_store:read(Store, <<"group/key">>, #{})),
    ?assertEqual({ok, [<<"key">>]}, hb_store:list(Store, <<"group">>, #{})),
    ?assertEqual(
        {ok, <<"value">>},
        hb_store:read(DataStore, <<"group/key">>, #{})
    ),
    Msg = #{ <<"key">> => <<"value">> },
    {ok, ID} = hb_cache:write(Msg, #{ <<"store">> => Store }),
    ?assertEqual({ok, Msg}, hb_cache:read(ID, #{ <<"store">> => Store })),
    ?assertEqual({ok, Msg}, hb_cache:read(ID, #{ <<"store">> => DataStore })),
    % The device has no `match' key, so a match returns not found.
    ?assertEqual({error, not_found}, hb_store:match(Store, Msg, #{})).

%% @doc A store that is not `trusted' only returns a value that has the ID
%% that was read.
untrusted_test() ->
    Opts = #{ <<"priv-wallet">> => ar_wallet:new() },
    Signed = hb_message:commit(#{ <<"key">> => <<"value">> }, Opts),
    ID = hb_message:id(Signed, signed, Opts),
    Other = hb_message:commit(#{ <<"key">> => <<"other">> }, Opts),
    Store =
        fun(Res) ->
            #{
                <<"store-module">> => ?MODULE,
                <<"device">> =>
                    #{
                        <<"read">> => fun(_, _, _) -> Res end,
                        <<"list">> => fun(_, _, _) -> {ok, [<<"key">>]} end
                    }
            }
        end,
    % A message with the ID is returned, without the key that its commitment
    % does not cover.
    Extra = Signed#{ <<"extra">> => <<"uncommitted">> },
    ?assertEqual({ok, Signed}, hb_store:read(Store({ok, Extra}), ID, Opts)),
    % A message with another ID is not found, and neither is a result that is
    % not a value.
    ?assertEqual(
        {error, not_found},
        hb_store:read(Store({ok, Other}), ID, Opts)
    ),
    ?assertEqual(
        {error, not_found},
        hb_store:read(Store({composite, [<<"key">>]}), ID, Opts)
    ),
    % A read of a key that is not an ID is not found, and neither is a list.
    ?assertEqual(
        {error, not_found},
        hb_store:read(Store({ok, <<"value">>}), <<ID/binary, "/key">>, Opts)
    ),
    ?assertEqual(
        {error, not_found},
        hb_store:list(Store({ok, Signed}), ID, Opts)
    ).

%% @doc The device of a store may read the node's other stores. Here the
%% device is `cache@1.0', which reads from the stores in the options that it
%% is called with.
node_stores_test() ->
    Local = hb_test_utils:test_store(),
    Store =
        #{
            <<"store-module">> => ?MODULE,
            <<"device">> => <<"cache@1.0">>
        },
    Opts = #{ <<"store">> => [Local, Store] },
    Msg = #{ <<"key">> => <<"value">> },
    {ok, ID} = hb_cache:write(Msg, #{ <<"store">> => Local }),
    ?assertEqual({ok, Msg}, hb_store:read(Store, ID, Opts)),
    % The device reads an ID that no store has from the node's stores. Its own
    % store is not one of them, so the device is not called again.
    ?assertEqual(
        {error, not_found},
        hb_cache:read(hb_util:human_id(crypto:strong_rand_bytes(32)), Opts)
    ),
    % The store returns not found while the node is loading its device.
    ?assertEqual(
        {error, not_found},
        hb_store:read(
            Store,
            ID,
            Opts#{ <<"resolving-devices">> => [<<"cache@1.0">>] }
        )
    ).

%% @doc A node reads a message by its ID from a store whose device has it, and
%% returns one of its keys over HTTP.
http_test() ->
    DataStore = hb_test_utils:test_store(),
    {ok, ID} =
        hb_cache:write(
            #{ <<"key">> => <<"value">> },
            #{ <<"store">> => DataStore }
        ),
    Node =
        hb_http_server:start_node(
            #{
                <<"store">> =>
                    [hb_test_utils:test_store(), test_store(DataStore)]
            }
        ),
    ?assertEqual(
        {ok, <<"value">>},
        hb_http:get(Node, <<"/", ID/binary, "/key">>, #{})
    ).
