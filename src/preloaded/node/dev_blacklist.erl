%%% @doc A request hook device for content moderation by blacklist.
%%%
%%% The node operator configures blacklist providers via the
%%% `blacklist-providers` key (a list) in the node message options. Each provider
%%% can be a message or a path that returns a message or binary. If a binary is
%%% returned from a provider, it is parsed as a newline-delimited list of IDs.
%%% Multiple providers are merged into a single cache (union of all IDs).
%%% 
%%% The device is intended for use as a request hook handler. It
%%% blocks requests when any ID present in the hook payload matches the active
%%% blacklist. The device also implements a `refresh` key that can be used to
%%% force a reload of the blacklist cache, potentially on node startup or on a 
%%% `~cron@1.0/every` trigger.
%%% 
%%% The principle of this device is the same as the content policies utilized in
%%% the Arweave network: No central enforcement, but each node is capable of
%%% enforcing its own content policies based on its own free choice and
%%% configuration.
%%%
%%% Configuration options:
%%% - blacklist-providers: List of providers to load in AO format.
%%% - blacklist-fallback: halt or continue.
%%%     - Halt waits for X milliseconds before sending 503.
%%%     - Continue allow the connection to fetch while blacklist is being loaded.
%%% - blacklist-timeout: How long should the request wait for the blacklist to be
%%%     loaded.
%%% - blacklist-whitelist: List of endpoint path that are always whitelisted.
-module(dev_blacklist).
-export([request/3, query/3]).

-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

%%% The default frequency at which the blacklist cache is refreshed in seconds.
-define(DEFAULT_REFRESH_FREQUENCY, 60 * 5).
-define(DEFAULT_REQUEST_TIMEOUT, 1000).
%% Fallback mode ptions: halt or continue
-define(DEFAULT_FALLBACK_MODE, halt).
-define(DEFAULT_WHITELIST, 
    [<<"/~hyperbuddy@1.0/metrics">>,
     <<"/~hyperbuddy@1.0/styles.css">>,
     <<"/~hyperbuddy@1.0/fonts.css">>,
     <<"/~hyperbuddy@1.0/script.js">>,
     <<"/~hyperbuddy@1.0/bundle.js">>]).

%% @doc Hook handler: block requests that involve blacklisted IDs.
-spec request(
    #{ _ => _ },
    #{ request := #{ path => binary(), _ => _ }, _ => _ },
    #{ _ => _ }
) -> {ok, #{ _ => _ }} | {error, #{ _ => _ }} | {blocked_txid, binary()}.
request(_Base, HookReq, Opts) ->
    ?event({hook_req, HookReq}),
    case hb_opts:get(blacklist_providers, false, Opts) of
        false -> 
            ?event({no_providers}),
            {ok, HookReq};
        _ ->
            case is_match(HookReq, Opts) of
                {blocked_txid, ID} ->
                    ?event(blacklist, {blocked, ID}, Opts),
                    % The refusal ends the `request' hook, so that no later
                    % handler, such as `router@1.0/preprocess', executes it.
                    {
                        error,
                        #{
                            <<"status">> => 451,
                            <<"reason">> => <<"content-policy">>,
                            <<"blocked-id">> => ID,
                            <<"body">> =>
                                <<
                                    "Requested message blocked by this node's ",
                                    "content policy. Blocked ID: ", ID/binary
                                >>
                        }
                    };
                Response ->
                    Response
            end
    end.

%% @doc Return the IDs of the request's `query' list that the blacklist
%% gives. A device that reads messages by IDs that the request hook did not see,
%% such as `query@1.0', asks for all of them at once. Before the blacklist
%% loads, it gives none.
query(_Base, Req, Opts) ->
    Table = cache_table_name(Opts),
    case is_initialized(Table) of
        true ->
            {ok, blocked(hb_maps:get(<<"query">>, Req, [], Opts), Table)};
        false ->
            {ok, []}
    end.

%% @doc Check if the message contains any blacklisted IDs.
is_match(Msg, Opts) ->
    WhitelistRoutes = hb_opts:get(blacklist_whitelist, ?DEFAULT_WHITELIST, Opts),
    Path = hb_maps:get(<<"path">>, maps:get(<<"request">>, Msg, #{}), no_path),
    case lists:member(Path, WhitelistRoutes) of 
        false -> 
            ?event({path_do_not_match_whitelist, {path, Path}}),
            case ensure_cache_table(Msg, Opts) of 
                {ok, Msg1} ->
                    IDs = collect_ids(Msg1, Opts),
                    case blocked(IDs, cache_table_name(Opts)) of
                        [] -> {ok, Msg1};
                        [ID|_] -> {blocked_txid, ID}
                    end;
                continue ->
                    {ok, Msg};
                {error, Msg1} ->
                    {error, Msg1}
            end;
        true ->
            ?event({path_match_whitelist, {path, Path}}),
            {ok, Msg}
    end.

%%% Internal

%% @doc Fetch blacklists from all configured providers and insert IDs into the
%% cache table.
fetch_and_insert_ids(Opts) ->
    Total =
        lists:foldl(
            fun(Provider, Acc) ->
                case fetch_single_provider(Provider, Opts) of
                    {ok, Count} -> Acc + Count;
                    {error, _} -> Acc
                end
            end,
            0,
            resolve_providers(Opts)
        ),
    Table = cache_table_name(Opts),
    ets:insert(Table, {<<"meta/last-refresh">>, os:system_time(millisecond)}),
    ?event(
        {table_inserted,
            {get_last_refresh, ets:lookup(Table, <<"meta/last-refresh">>)},
            {is_initialized, is_initialized(Table)}
        }
    ),
    ?event(blacklist_short, {fetched_and_inserted_ids, Total}, Opts),
    {ok, Total}.

%% @doc Refresh the blacklist without allowing a failure to stop future refreshes.
refresh_cache(Opts) ->
    try fetch_and_insert_ids(Opts)
    catch
        _:Reason:Stacktrace ->
            ?event(error, {blacklist_refresh_error,
                {reason, Reason}, 
                {stacktrace, Stacktrace}}),
            {error, Reason}
    end.

%% @doc Resolve the configured providers into a list.
resolve_providers(Opts) ->
    case hb_opts:get(blacklist_providers, [], Opts) of
        Providers when is_list(Providers) -> Providers;
        _ -> []
    end.

%% @doc Fetch a single provider's blacklist and insert its IDs into the cache.
fetch_single_provider(Provider, Opts) ->
    try
        case execute_provider(Provider, Opts) of
            {ok, Blacklist} ->
                {ok, IDs} = parse_blacklist(Blacklist, Opts),
                ?event({parsed_blacklist, {ids_lengh, length(IDs)}}),
                BlacklistID = hb_message:id(Blacklist, all, Opts),
                ?event({update_blacklist_cache,
                    {ids_lengh, length(IDs)}, {blacklist_id, BlacklistID}}),
                Table = cache_table_name(Opts),
                {ok, insert_ids(IDs, BlacklistID, Table, Opts)};
            {error, _} = Error ->
                ?event({execute_provider_error, Error}),
                Error
        end
    catch
        Type:Reason ->
            ?event({provider_fetch_error,
                {type, Type}, {reason, Reason}, {provider, Provider}}),
            {error, {Type, Reason}}
    end.

%% @doc Execute the blacklist provider, returning the result.
execute_provider(Provider, Opts) ->
    ?event({execute_provider, {provider, Provider}}),
    case hb_cache:ensure_loaded(Provider, Opts) of
        Bin when is_binary(Bin) -> hb_ao:resolve(#{ <<"path">> => Bin }, Opts);
        Msg when is_map(Msg) -> hb_ao:resolve(Msg, Opts);
        Msgs when is_list(Msgs) -> hb_ao:resolve_many(Msgs, Opts)
    end.

%% @doc Parse the blacklist body, returning a list of IDs.
parse_blacklist(Link, Opts) when ?IS_LINK(Link) ->
    parse_blacklist(hb_cache:ensure_loaded(Link, Opts), Opts);
parse_blacklist(Body, _Opts) when is_list(Body) ->
    {ok, lists:filtermap(fun parse_blacklist_line/1, Body)};
parse_blacklist(Msg, Opts) when is_map(Msg) ->
    maybe
        {ok, Body} = hb_maps:find(<<"body">>, Msg, Opts),
        parse_blacklist(Body, Opts)
    end;
parse_blacklist(Body, _Opts) when is_binary(Body) ->
    Lines = binary:split(Body, <<"\n">>, [global]),
    {ok, lists:filtermap(fun parse_blacklist_line/1, Lines)}.

%% @doc Parse a single line of the blacklist body, returning the ID if it is valid,
%% and `false' otherwise.
parse_blacklist_line(Line) ->
    case trim_ascii(Line) of
        <<>> -> false;
        <<"#", _/binary>> -> false;
        ID when ?IS_ID(ID) -> {true, hb_util:human_id(ID)};
        _ -> false
    end.

%% @doc Fast ASCII-only whitespace trim (strips \r, \n, \s, \t).
%% Avoids Unicode machinery of string:trim/2 for performance.
trim_ascii(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t; C =:= $\r; C =:= $\n ->
    trim_ascii(Rest);
trim_ascii(Bin) ->
    trim_ascii_right(Bin, byte_size(Bin)).

trim_ascii_right(_, 0) -> <<>>;
trim_ascii_right(Bin, Len) ->
    case binary:at(Bin, Len - 1) of
        C when C =:= $\s; C =:= $\t; C =:= $\r; C =:= $\n ->
            trim_ascii_right(Bin, Len - 1);
        _ ->
            binary:part(Bin, 0, Len)
    end.

%% @doc Collect all IDs found as elements of a given message.
collect_ids(Msg, Opts) -> lists:usort(collect_ids(Msg, [], Opts)).
collect_ids(Bin, Acc, _Opts) when ?IS_ID(Bin) -> [hb_util:human_id(Bin) | Acc];
collect_ids(<<Scheme:2/binary, ":", Rest/binary>>, Acc, _Opts)
        when Scheme =:= <<"ao">>; Scheme =:= <<"ni">> ->
    % The binary is an `ao:' URI or a `ni:' name. We percent-decode it as
    % `hb_singleton' decodes the path of an `ao:' URI, then collect every ID
    % that it contains, wherever it appears. A URI that cannot be decoded
    % cannot be read either, so we scan it as it is.
    Decoded =
        case catch uri_string:unquote(Rest) of
            DecodedBin when is_binary(DecodedBin) -> DecodedBin;
            _ -> Rest
        end,
    lists:foldl(
        fun collect_path_id/2,
        Acc,
        re:split(Decoded, <<"[^A-Za-z0-9_-]+">>, [{return, binary}])
    );
collect_ids(Bin, Acc, _Opts) when is_binary(Bin) -> Acc;
collect_ids({as, _, Msg}, Acc, Opts) -> collect_ids(Msg, Acc, Opts);
collect_ids({resolve, Msgs}, Acc, Opts) -> collect_ids(Msgs, Acc, Opts);
collect_ids({link, Path, _}, Acc, Opts) ->
    collect_path_id(Path, collect_ids(Path, Acc, Opts));
collect_ids(Msg, Acc, Opts) when is_map(Msg) ->
    Acc1 = collect_ids(maps:get(<<"path">>, Msg, undefined), Acc, Opts),
    Acc2 = collect_commitment_ids(maps:get(<<"commitments">>, Msg, #{}), Acc1, Opts),
    maps:fold(
        fun(_Key, Value, AccIn) -> collect_ids(Value, AccIn, Opts) end,
        Acc2,
        Msg
    );
collect_ids(List, Acc, Opts) when is_list(List) ->
    lists:foldl(
        fun(Elem, AccIn) -> collect_ids(Elem, AccIn, Opts) end,
        Acc,
        List
    );
collect_ids(_Other, Acc, _Opts) -> Acc.

collect_path_id(Path, Acc) when ?IS_ID(Path) ->
    [hb_util:human_id(Path) | Acc];
collect_path_id(Path, Acc) when is_binary(Path) ->
    case binary:split(Path, <<"/">>) of
        [ID | _] when ?IS_ID(ID) -> [hb_util:human_id(ID) | Acc];
        _ -> Acc
    end;
collect_path_id(_Path, Acc) ->
    Acc.

collect_commitment_ids(Commitments, Acc, _Opts) when is_map(Commitments) ->
    lists:foldl(
        fun(Key, AccIn) -> collect_path_id(Key, AccIn) end,
        Acc,
        maps:keys(Commitments)
    );
collect_commitment_ids(Commitments, Acc, Opts) ->
    collect_ids(Commitments, Acc, Opts).

%% @doc Insert a list of IDs into the cache table, returning the number of new IDs
%% inserted. Each ID is inserted as a key with the current timestamp as the value.
insert_ids([], _Value, _Table, _Opts) -> 0;
insert_ids([ID | IDs], Value, Table, Opts) when ?IS_ID(ID) ->
    case ets:lookup(Table, ID) of
        [] ->
            ets:insert(Table, {ID, Value}),
            1 + insert_ids(IDs, Value, Table, Opts);
        _ -> insert_ids(IDs, Value, Table, Opts)
    end.

%% @doc Ensure the cache table exists. While the blacklist loads, `halt' waits
%% for it up to `blacklist-timeout', then gives 503, and `continue' returns
%% `continue': the request is served without a check, as the table may not
%% exist yet.
ensure_cache_table(Msg, Opts) ->
    %% Options: 
    %% - continue: Don't wait for blacklist to be initialized
    %% - halt: Close connection with HTTP 503 if not initilalized
    FallbackMode = hb_opts:get(blacklist_fallback, ?DEFAULT_FALLBACK_MODE, Opts),
    RequestTimeout = hb_opts:get(blacklist_timeout, ?DEFAULT_REQUEST_TIMEOUT, Opts),
    TableName = cache_table_name(Opts),
    case is_initialized(TableName) of
        true -> {ok, Msg};
        false ->
            hb_name:singleton(
                TableName,
                fun() ->
                    ?event({creating_table, TableName}),
                    ets:new(
                        TableName,
                        [
                            named_table,
                            set,
                            public,
                            {read_concurrency, true},
                            {write_concurrency, true}
                        ]
                    ),
                    ?event({table_created, TableName}),
                    refresh_cache(Opts),
                    refresh_loop(Opts)
                end
            ),
            case hb_util:atom(FallbackMode) of
                continue -> continue;
                halt ->
                    IsInitialized = 
                        hb_util:wait_until(
                            fun() -> is_initialized(TableName) end,
                            RequestTimeout
                        ),
                    case IsInitialized of
                        true -> {ok, Msg};
                        false -> 
                            {error, Msg#{
                                <<"status">> => 503, 
                                <<"body">> => <<"Loading blacklist ...">>
                            }}
                    end
            end
    end.

%% @doc Check if the cache table is initialized. We do this by checking that the
%% `meta/last-refresh' key is present, although we do not care about its value.
is_initialized(TableName) ->
    ets:info(TableName) =/= undefined
        andalso ets:lookup(TableName, <<"meta/last-refresh">>) =/= [].

%% @doc Return the IDs of a list that the cache table gives.
blocked(IDs, Table) ->
    [ID || ID <- IDs, ets:lookup(Table, ID) =/= []].

%% @doc Loop that periodically refreshes the blacklist cache. Runs on the 
%% singleton process that is responsible for the cache ets table.
refresh_loop(Opts) ->
    timer:send_after(
        hb_util:int(
            hb_opts:get(
                blacklist_refresh_frequency,
                ?DEFAULT_REFRESH_FREQUENCY,
                Opts
            )
        ) * 1000,
        self(),
        refresh
    ),
    receive
        refresh ->
            refresh_cache(Opts),
            refresh_loop(Opts);
        stop -> ok
    end.

%% @doc Calculate the name of the cache table given the `Opts`.
cache_table_name(Opts) ->
    Address = hb_opts:address(hb:wallet(), Opts),
    binary_to_atom(<<"~blacklist@1.0/cache/", Address/binary>>).

%%% Tests

setup_test_env() ->
    %% We need to create a new priv-wallet to avoid conflict when starting a
    %% new node from an existing priv-wallet address.
    Opts0 = #{
        <<"store">> => hb_test_utils:test_store(),
        <<"priv-wallet">> => ar_wallet:new(),
        <<"on">> => #{<<"request">> => #{ <<"device">> => <<"blacklist@1.0">> }}
    },
    Msg1 = hb_message:commit(#{ <<"body">> => <<"test-1">> }, Opts0),
    Msg2 = hb_message:commit(#{ <<"body">> => <<"test-2">> }, Opts0),
    Msg3 = hb_message:commit(#{ <<"body">> => <<"test-3">> }, Opts0),
    SignedID1 = hb_message:id(Msg1, signed, Opts0),
    {ok, UnsignedID1} = hb_cache:write(Msg1, Opts0),
    {ok, UnsignedID2} = hb_cache:write(Msg2, Opts0),
    {ok, UnsignedID3} = hb_cache:write(Msg3, Opts0),
    Blacklist =
        #{
            <<"data-protocol">> => <<"content-policy">>,
            <<"body">> => <<SignedID1/binary, "\n", UnsignedID2/binary, "\n">>
        },
    BlacklistMsg = hb_message:commit(Blacklist, Opts0),
    {ok, BlacklistID} = hb_cache:write(BlacklistMsg, Opts0),
    ?event(
        {test_env_setup,
            {opts, Opts0},
            {signed_id1, SignedID1},
            {unsigned_id2, UnsignedID2},
            {unsigned_id3, UnsignedID3},
            {blocked, [SignedID1, UnsignedID2]}
        }
    ),
    {ok, #{
        opts => Opts0,
        signed1=> SignedID1,
        unsigned1 => UnsignedID1,
        unsigned2=> UnsignedID2,
        unsigned3 => UnsignedID3,
        blacklist => BlacklistID
    }}.

%% @doc Opaque content is not a list of references, but an ID value is checked.
opaque_content_test() ->
    {ok, #{opts := Opts0, signed1 := ID,
        blacklist := BlacklistID}} = setup_test_env(),
    Opts = Opts0#{ <<"blacklist-providers">> => [BlacklistID] },
    Base = #{ <<"device">> => <<"blacklist@1.0">> },
    Req = #{
        <<"path">> => <<"request">>,
        <<"request">> => #{ <<"path">> => <<"/fixture">> }
    },
    Body = <<"Opaque content mentioning ", ID/binary, ", with %00 bytes.">>,
    ?assertMatch(
        {ok, #{ <<"body">> := Body }},
        hb_ao:resolve(Base, Req#{ <<"body">> => Body }, Opts)
    ),
    ?assertMatch(
        {error, #{ <<"status">> := 451, <<"blocked-id">> := ID }},
        hb_ao:resolve(Base, Req#{ <<"body">> => ID }, Opts)
    ).

%% @doc Test the blacklist device with a static blacklist that is in the local
%% store.
basic_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned3 := UnsignedID3,
        blacklist := BlacklistID
    }} = setup_test_env(),
    Opts1 = Opts0#{ <<"blacklist-providers">> => [BlacklistID]},
    Node = hb_http_server:start_node(Opts1),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ?assertMatch(
        {error,
            #{
                <<"status">> := 451,
                <<"reason">> := <<"content-policy">>
            }},
        hb_http:get(Node, SignedID1, Opts1)
    ),
    % `query' gives the blocked IDs of a list, at once.
    ?assertEqual(
        {ok, [SignedID1]},
        query(#{}, #{ <<"query">> => [SignedID1, UnsignedID3] }, Opts1)
    ),
    % A blocked ID inside a parenthesized path part is blocked too.
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, <<"/(/", SignedID1/binary, ")/body">>, Opts1)
    ),
    % A blocked ID inside an `ao:' URI or a `ni:' name is blocked too, whether
    % it is given as a path part or as the value of a link.
    lists:foreach(
        fun(Req) ->
            ?assertMatch(
                {error, #{ <<"status">> := 451 }},
                hb_http:get(Node, Req, Opts1)
            )
        end,
        [
            <<"/ao:", SignedID1/binary, "/body">>,
            <<"/ni:%2f%2f%2fsha-256;", SignedID1/binary>>,
            #{
                <<"path">> => <<"/x/body">>,
                <<"x">> => <<"ao:", SignedID1/binary>>
            }
        ]
    ),
    % A provider given as a message is read as well.
    MsgProviderNode =
        hb_http_server:start_node(
            Opts1#{
                <<"priv-wallet">> => ar_wallet:new(),
                <<"blacklist-providers">> => [#{ <<"path">> => BlacklistID }]
            }
        ),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(MsgProviderNode, SignedID1, Opts1)
    ),
    % A binary `blacklist-fallback', as a config file gives it, is read. With
    % `continue', a request is served while the blacklist loads, also before
    % its table exists: the test process takes the name of the process that
    % loads the blacklist, so the table is not created.
    Wallet = ar_wallet:new(),
    Table = cache_table_name(#{ <<"priv-wallet">> => Wallet }),
    ok = hb_name:register(Table, self()),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(
            hb_http_server:start_node(
                Opts1#{
                    <<"priv-wallet">> => Wallet,
                    <<"blacklist-fallback">> => <<"continue">>
                }
            ),
            <<"/", UnsignedID3/binary, "/body">>,
            Opts1
        )
    ),
    hb_name:unregister(Table),
    ok.

%% @doc A blocked request ends the `request' hook, so that a later handler does
%% not relay it: a routed request with a blocked ID is refused, and one without
%% is relayed to the route's node.
routed_request_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        blacklist := BlacklistID
    }} = setup_test_env(),
    Backend =
        hb_http_server:start_node(
            #{
                <<"store">> => hb_test_utils:test_store(),
                <<"priv-wallet">> => BackendWallet = ar_wallet:new()
            }
        ),
    Opts1 =
        Opts0#{
            <<"blacklist-providers">> => [BlacklistID],
            <<"on">> =>
                #{
                    <<"request">> =>
                        [
                            #{ <<"device">> => <<"blacklist@1.0">> },
                            #{
                                <<"device">> => <<"router@1.0">>,
                                <<"path">> => <<"preprocess">>
                            }
                        ]
                },
            <<"routes">> =>
                [
                    #{
                        <<"template">> => <<"^/~meta@1\\.0/info/address">>,
                        <<"node">> =>
                            #{
                                <<"match">> => <<"^/.*">>,
                                <<"with">> =>
                                    <<Backend/binary, "~apply@1.0/user-path">>
                            }
                    }
                ]
        },
    Node = hb_http_server:start_node(Opts1),
    ?assertEqual(
        {ok, hb_util:human_id(ar_wallet:to_address(BackendWallet))},
        hb_http:get(Node, <<"/~meta@1.0/info/address">>, Opts1)
    ),
    ?assertMatch(
        {error, #{ <<"status">> := 451, <<"blocked-id">> := SignedID1 }},
        hb_http:get(
            Node,
            <<"/~meta@1.0/info/address?ref=", SignedID1/binary>>,
            Opts1
        )
    ).

%% @doc A refused read is not cached.
refused_read_not_cached_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned1 := UnsignedID1,
        unsigned3 := UnsignedID3,
        blacklist := BlacklistID
    }} = setup_test_env(),
    Origin = hb_http_server:start_node(Opts0#{ <<"on">> => #{} }),
    Local = hb_test_utils:test_store(),
    Opts = #{
        <<"priv-wallet">> => ar_wallet:new(),
        <<"store">> =>
            [
                Local,
                #{
                    <<"store-module">> => hb_store_remote_node,
                    <<"node">> => Origin,
                    <<"local-store">> => [Local]
                }
            ],
        <<"blacklist-providers">> => [BlacklistID],
        <<"on">> =>
            #{
                <<"request">> =>
                    [
                        #{ <<"device">> => <<"manifest@1.0">> },
                        #{ <<"device">> => <<"blacklist@1.0">> }
                    ]
            }
    },
    Node = hb_http_server:start_node(Opts),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts)
    ),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, SignedID1, Opts)
    ),
    ?assertMatch(
        {ok, _},
        hb_cache:read(UnsignedID3, #{ <<"store">> => [Local] })
    ),
    ?assertMatch(
        {error, not_found},
        hb_cache:read(UnsignedID1, #{ <<"store">> => [Local] })
    ).

%% @doc Ensure that the default provider does not block any requests.
first_request_always_return_503_test() ->
    {ok, #{
        opts := Opts0,
        unsigned3 := UnsignedID3
    }} = setup_test_env(),
    %% Try to call an external node to force take more time 
    %% to initialize.
    Opts1 = 
        Opts0#{
            <<"blacklist-providers">> => [<<"/~test-device@1.0/delay?duration=200">>]
        },
    Node = hb_http_server:start_node(Opts1#{ <<"blacklist-timeout">> => 0}),
    ?assertMatch(
        {failure, #{<<"status">> := 503, <<"body">> := <<"Loading blacklist ...">>}},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ).

%% @doc Ensure that the default provider does not block any requests.
default_provider_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned3 := UnsignedID3
    }} = setup_test_env(),
    Opts1 = Opts0#{ <<"blacklist-providers">> => [] },
    Node = hb_http_server:start_node(Opts1),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ?assertMatch(
        {ok, <<"test-1">>},
        hb_http:get(Node, <<SignedID1/binary, "/body">>, Opts1)
    ),
    ok.

%% @doc Test the blacklist device with a blacklist that is provided via HTTP.
blacklist_from_external_http_test() ->
    {ok, #{
        opts := RemoteOpts = #{ <<"store">> := RootStore },
        signed1 := SignedID1,
        unsigned3 := UnsignedID3,
        blacklist := BlacklistID
    }} = setup_test_env(),
    % Start a node that we will ask to provide the blacklist via HTTP.
    BlacklistHostNode = hb_http_server:start_node(RemoteOpts),
    % Start a node that will use the blacklist host node to provide the blacklist
    % via HTTP.
    NodeOpts = 
        #{
            <<"store">> => RootStore,
            <<"priv-wallet">> => ar_wallet:new(),
            <<"hosts-block-internal">> => false,
            <<"blacklist-providers">> =>
                [<<
                    "/~relay@1.0/call?relay-method=GET&relay-path=",
                        BlacklistHostNode/binary, BlacklistID/binary
                >>]
        },
    Node = hb_http_server:start_node(NodeOpts),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, NodeOpts)
    ),
    ?assertMatch(
        {error,
            #{
                <<"status">> := 451,
                <<"reason">> := <<"content-policy">>
            }},
        hb_http:get(Node, SignedID1, NodeOpts)
    ).

%% @doc Test that multiple providers merge their blacklists.
multiple_providers_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned2 := UnsignedID2,
        unsigned3 := UnsignedID3
    }} = setup_test_env(),
    Blacklist1 = #{
        <<"data-protocol">> => <<"content-policy">>,
        <<"body">> => <<SignedID1/binary, "\n">>
    },
    Blacklist2 = #{
        <<"data-protocol">> => <<"content-policy">>,
        <<"body">> => <<UnsignedID2/binary, "\n">>
    },
    BlacklistMsg1 = hb_message:commit(Blacklist1, Opts0),
    BlacklistMsg2 = hb_message:commit(Blacklist2, Opts0),
    {ok, BlacklistID1} = hb_cache:write(BlacklistMsg1, Opts0),
    {ok, BlacklistID2} = hb_cache:write(BlacklistMsg2, Opts0),
    Opts1 = Opts0#{
        <<"blacklist-providers">> => [BlacklistID1, BlacklistID2]
    },
    Node = hb_http_server:start_node(Opts1),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, SignedID1, Opts1)
    ),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, <<"/", UnsignedID2/binary>>, Opts1)
    ),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ok.

%% @doc Test that a failing provider does not prevent other providers from
%% contributing entries.
provider_failure_resilience_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned3 := UnsignedID3,
        blacklist := BlacklistID
    }} = setup_test_env(),
    BadProvider = <<"aaaabbbbccccddddeeeeffffgggghhhhiiiijjjjkkkk">>,
    Opts1 = Opts0#{ <<"blacklist-providers">> => [BadProvider, BlacklistID]},
    Node = hb_http_server:start_node(Opts1),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, SignedID1, Opts1)
    ),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ok.

%% @doc Test that the blacklist cache is refreshed periodically.
refresh_periodically_test() ->
    {ok, #{
        opts := Opts0,
        signed1 := SignedID1,
        unsigned3 := UnsignedID3
    }} = setup_test_env(),
    InitialBlacklist =
        #{
            <<"data-protocol">> => <<"content-policy">>,
            <<"body">> => SignedID1
        },
    BlacklistMsg = hb_message:commit(InitialBlacklist, Opts0),
    {ok, InitialBlacklistID} = hb_cache:write(BlacklistMsg, Opts0),
    ok = hb_cache:link(InitialBlacklistID, <<"mutable">>, Opts0),
    UpdatedBlacklist =
        #{
            <<"data-protocol">> => <<"content-policy">>,
            <<"body">> => <<SignedID1/binary, "\n", UnsignedID3/binary, "\n">>
        },
    UpdatedBlacklistMsg = hb_message:commit(UpdatedBlacklist, Opts0),
    {ok, UpdatedBlacklistID} = hb_cache:write(UpdatedBlacklistMsg, Opts0),
    ok = hb_cache:link(InitialBlacklistID, <<"mutable">>, Opts0),
    Opts1 = Opts0#{
        <<"blacklist-providers">> => [<<"/~cache@1.0/read?read=mutable">>],
        <<"blacklist-refresh-frequency">> => 1
    },
    Node = hb_http_server:start_node(Opts1),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, SignedID1, Opts1)
    ),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ok = hb_cache:link(UpdatedBlacklistID, <<"mutable">>, Opts0),
    ?assertMatch(
        {ok, <<"test-3">>},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    timer:sleep(1000),
    ?assertMatch(
        {error, #{ <<"status">> := 451 }},
        hb_http:get(Node, <<"/", UnsignedID3/binary, "/body">>, Opts1)
    ),
    ok.

%% @doc Test that a failed refresh does not stop the periodic refresh loop.
refresh_error_resilience_test_parallel() ->
    Opts = #{
        <<"priv-wallet">> => ar_wallet:new(),
        <<"blacklist-refresh-frequency">> => 1
    },
    erlang:trace_pattern({?MODULE, fetch_and_insert_ids, 1}, true, [local]),
    Pid = spawn(fun() -> refresh_loop(Opts) end),
    erlang:trace(Pid, true, [call]),
    try
        assert_refreshes(Pid, 2)
    after
        Pid ! stop,
        erlang:trace_pattern(
            {?MODULE, fetch_and_insert_ids, 1}, false, [local]
        )
    end.

%% @doc Wait for the refresh loop to attempt the expected number of refreshes.
assert_refreshes(_Pid, 0) -> ok;
assert_refreshes(Pid, Count) ->
    receive
        {trace, Pid, call, {?MODULE, fetch_and_insert_ids, [_Opts]}} ->
            assert_refreshes(Pid, Count - 1)
    after 3000 ->
        ?assert(false)
    end.

%% @doc Test that parse_blacklist/2 can handle 1 million IDs within 2000ms.
parse_blacklist_performance_test() ->
    GenID = fun() ->
        B64 = base64:encode(crypto:strong_rand_bytes(32)),
        %% base64:encode of 32 bytes = 44 chars (with 1 '=' padding).
        %% Taking the first 43 chars gives a valid 43-byte binary ID.
        binary:part(B64, 0, 43)
    end,
    IDs = [GenID() || _ <- lists:seq(1, 1000000)],
    Body = iolist_to_binary(lists:join(<<"\n">>, IDs)),
    Start = erlang:monotonic_time(millisecond),
    {ok, Parsed} = parse_blacklist(Body, #{}),
    Duration = erlang:monotonic_time(millisecond) - Start,
    ?assert(length(Parsed) =:= 1000000),
    ?assert(Duration =< 2000).
