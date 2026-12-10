%%% @doc Check cold and warm GraphQL block lookups against legacy height aliases.
-module(block_fallback_validation).
-include_lib("eunit/include/eunit.hrl").

validation_test_() ->
    Flag = <<"query-arweave-memoize-block-heights">>,
    [{timeout, 120, fun() -> ranges(Options, Scans) end} ||
        {Options, Scans} <- [{#{}, 1}, {#{Flag => false}, 1}, {#{Flag => true}, 0}]].

%% @doc Check shared ends and replaced headers with and without stored hints.
ranges(Options, WarmScans) ->
    Store = hb_test_utils:test_store(hb_store_lmdb),
    Blocks = hb_test_utils:test_store(hb_store_lmdb),
    BlockOpts = #{ <<"store">> => [Blocks] },
    Opts = Options#{ <<"store">> => [Store], <<"arweave-block-store">> => [Blocks],
        <<"priv-wallet">> => ar_wallet:new(),
        <<"match-index">> => [Store#{ <<"from-list">> => <<"~match@1.0/entries">> }],
        <<"query-arweave-remote-block-ranges">> => false },
    [A, Z, B] = [write_tx(Offset, Opts) || Offset <- [5, 10, 15]],
    write_header(1, 10, 10, [A], BlockOpts),
    write_header(2, 10, 0, [Z], BlockOpts),
    write_header(3, 30, 20, [B], BlockOpts),
    Expected = #{ A => 1, Z => 2, B => 3 },
    Node = hb_http_server:start_node(Opts),
    Trace = {hb_cache, list_numbered, 2},
    try
        1 = erlang:trace_pattern(Trace, true, [call_count]),
        Check = fun(Heights, Scans) ->
            {call_count, Before} = erlang:trace_info(Trace, call_count),
            ?assertEqual(Heights, query(Node, Opts)),
            {call_count, After} = erlang:trace_info(Trace, call_count),
            ?assertEqual(Scans, After - Before)
        end,
        Check(Expected, 1),
        Check(Expected, WarmScans),
        case WarmScans of
            1 -> ?assertEqual({error, not_found}, hb_store:list(
                <<"~arweave@2.9/cached-block-ranges">>, BlockOpts));
            0 -> ok
        end,
        write_header(3, 12, 2, [], BlockOpts),
        Check(Expected#{ B := null }, 1),
        write_header(4, 40, 28, [B], BlockOpts),
        Check(Expected#{ B := 4 }, 1),
        Check(Expected#{ B := 4 }, WarmScans),
        ?assertEqual({ok, []}, hb_ao:resolve(<<"~arweave@2.9/blocks">>, Opts))
    after
        erlang:trace_pattern(Trace, false, [call_count]),
        cowboy:stop_listener(hb_opts:address(Opts)),
        hb_store:stop(Blocks),
        hb_store:stop(Store)
    end.

%% @doc Seed the height alias layout found on an existing node.
write_header(H, End, Size, TXs, Opts) ->
    {ok, ID} = hb_cache:write(#{ <<"height">> => H, <<"weave-size">> => End,
        <<"block-size">> => Size, <<"txs">> => TXs }, Opts),
    ok = hb_cache:link(ID, <<"~arweave@2.9/block/height/", (hb_util:bin(H))/binary>>, Opts).

write_tx(Offset, Opts) ->
    Msg = hb_message:commit(#{ <<"type">> => <<"Probe">>,
        <<"probe">> => hb_util:bin(Offset) }, Opts, <<"tx@1.0">>),
    {ok, _} = hb_cache:write(hb_private:set(Msg, <<"offset">>, Offset, Opts), Opts),
    hb_message:id(Msg, signed, Opts).

query(Node, Opts) ->
    Q = <<"query{transactions(tags:[{name:\"type\",values:[\"Probe\"]}])",
        "{edges{node{id block{height}}}}}">>,
    {ok, Reply} = hb_http:post(Node, #{ <<"path">> => <<"~query@1.0/graphql">>,
        <<"content-type">> => <<"application/json">>,
        <<"body">> => hb_json:encode(#{ <<"query">> => Q }) }, Opts),
    Response = hb_json:decode(maps:get(<<"body">>, Reply)),
    ?assertEqual([], maps:get(<<"errors">>, Response, [])),
    #{ <<"data">> := #{ <<"transactions">> := #{ <<"edges">> := Edges }}} = Response,
    maps:from_list([{ID, case Block of null -> null; #{ <<"height">> := H } -> H end}
        || #{ <<"node">> := #{ <<"id">> := ID, <<"block">> := Block }} <- Edges]).
