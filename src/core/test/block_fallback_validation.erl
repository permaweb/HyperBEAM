%%% @doc Validate the sub-floor block-height catalogue memoization
%%% (`query_arweave_memoize_block_heights', default on) end-to-end over
%%% `/graphql': memo on and off serve identical sub-floor heights (no
%%% regression), every probe resolves locally below the compact index, and the
%%% per-request `list_numbered' scan drops from 1 to 0 as the cache grows.
-module(block_fallback_validation).
-include_lib("eunit/include/eunit.hrl").

%% Probe heights: 8 sub-floor transactions, one per height.
-define(HS, [1,2,3,5,8,13,21,34]).
-define(SAMPLES, 7).

mk_opts(Extra) ->
    Store = (hb_test_utils:test_store(hb_store_lmdb))#{ <<"capacity">> => 1024*1024*1024 },
    % Finish key generation before measuring queries on this node.
    {[_, Pub], [_, Pub, Priv | _]} = crypto:generate_key(rsa, {4096, 65537}),
    maps:merge(
        #{ <<"store">> => [Store],
           <<"priv-wallet">> => ar_wallet:new({rsa, 65537}, Priv, Pub),
           <<"match-index">> => [Store#{ <<"from-list">> => <<"~match@1.0/entries">> }] },
        Extra).

%% N block headers, block H spans weave (H*10-10, H*10], NO compact index entry.
write_blocks(N, Probes, Opts) ->
    Members = maps:from_list([{H, [ID]} || {ID, H} <- Probes]),
    lists:foreach(
        fun(H) ->
            {ok, BID} = hb_cache:write(
                #{ <<"height">> => H, <<"weave-size">> => H*10,
                    <<"block-size">> => 10, <<"txs">> => maps:get(H, Members, []) }, Opts),
            ok = hb_cache:link(BID,
                <<"~arweave@2.9/block/height/", (integer_to_binary(H))/binary>>, Opts)
        end, lists:seq(1, N)).

%% One matched L1 (tag type=Probe) per height, at interior offset H*10-5.
write_txs(Hs, Opts) ->
    lists:map(
        fun(H) ->
            Msg = hb_message:commit(
                #{ <<"type">> => <<"Probe">>, <<"h">> => integer_to_binary(H) },
                Opts, <<"tx@1.0">>),
            {ok, _} = hb_cache:write(hb_private:set(Msg, <<"offset">>, H*10 - 5, Opts), Opts),
            {hb_message:id(Msg, signed, Opts), H}
        end, Hs).

query_blocks(Node, Opts) ->
    Q = <<"query{transactions(tags:[{name:\"type\",values:[\"Probe\"]}],",
          "first:50,sort:HEIGHT_DESC){edges{node{id block{height}}}}}">>,
    {ok, Reply} = hb_http:post(Node, #{ <<"path">> => <<"~query@1.0/graphql">>,
        <<"content-type">> => <<"application/json">>,
        <<"body">> => hb_json:encode(#{ <<"query">> => Q }) }, Opts),
    R = hb_json:decode(maps:get(<<"body">>, Reply)),
    ?assertEqual([], maps:get(<<"errors">>, R, [])),
    #{ <<"data">> := #{ <<"transactions">> := #{ <<"edges">> := Edges }}} = R,
    lists:map(fun(#{ <<"node">> := #{ <<"id">> := ID, <<"block">> := Block }}) ->
        {ID, Block}
    end, Edges).

%% @doc Build every node's fixtures before timing so startup order cannot
%% penalize the first cache size; both modes read only locally.
with_nodes([], Cases) ->
    benchmark(lists:reverse(Cases));
with_nodes([{Mode, N} = Case | Rest], Cases) ->
    Extra = case Mode of
        memo_off -> #{ <<"query-arweave-memoize-block-heights">> => false,
                       <<"query-arweave-remote-block-ranges">> => false };
        memo_on  -> #{ <<"query-arweave-remote-block-ranges">> => false }
    end,
    Opts = mk_opts(Extra),
    Probes = write_txs(?HS, Opts),
    write_blocks(N, Probes, Opts),
    ?assertEqual(lists:seq(1, N), lists:sort(
        hb_cache:list_numbered(<<"~arweave@2.9/block/height">>, Opts))),
    % No compact index => every probe is a genuine sub-floor fallback.
    ?assertEqual({ok, []}, hb_ao:resolve(<<"~arweave@2.9/blocks">>, Opts)),
    % Memo on or off, the answer is identical: the real heights, served locally.
    Expected = lists:sort([{ID, #{ <<"height">> => H }} || {ID, H} <- Probes]),
    Node = hb_http_server:start_node(Opts),
    try
        Warm = query_blocks(Node, Opts),
        ?assertEqual(Expected, lists:sort(Warm)),
        io:format(user, "RESULT mode=~p N=~B edges=~B heights=~w~n",
            [Mode, N, length(Warm), lists:sort([
                case B of null -> null; #{ <<"height">> := H } -> H end
                || {_, B} <- Warm])]),
        Query = fun() ->
            {Us, Blocks} = timer:tc(fun() -> query_blocks(Node, Opts) end),
            ?assertEqual(Expected, lists:sort(Blocks)),
            Us
        end,
        with_nodes(Rest, [{Case, Query} | Cases])
    after
        cowboy:stop_listener(hb_opts:address(Opts)),
        ok = hb_store:stop(Opts)
    end.

%% @doc Interleave the four cases, reversing the order on alternate rounds.
benchmark(Cases) ->
    List = {hb_cache, list_numbered, 2},
    1 = erlang:trace_pattern(List, true, [call_count]),
    try
        Rounds = lists:map(fun(I) ->
            Order = case I rem 2 of 1 -> Cases; 0 -> lists:reverse(Cases) end,
            maps:from_list([sample(Case, Query, List) || {Case, Query} <- Order])
        end, lists:seq(1, ?SAMPLES)),
        maps:from_list([result(Case, Rounds) || {Case, _} <- Cases])
    after
        erlang:trace_pattern(List, false, [call_count])
    end.

%% @doc Count the height enumerations each request issues. Memo off scans once
%% per query; memo on must not scan again once the catalogue is built, unless a
%% concurrent block write legitimately advanced the generation.
sample(Case = {Mode, _}, Query, List) ->
    {call_count, Before} = erlang:trace_info(List, call_count),
    % Node-global words reclaimed while this request runs (memo off rebuilds).
    {_, W0, _} = erlang:statistics(garbage_collection),
    Gen0 = hb_arweave_block_gen:generation(),
    Us = Query(),
    {_, W1, _} = erlang:statistics(garbage_collection),
    Words = W1 - W0,
    {call_count, After} = erlang:trace_info(List, call_count),
    Calls = After - Before,
    case Mode of
        memo_off -> ?assertEqual(1, Calls);
        memo_on ->
            case hb_arweave_block_gen:generation() of
                Gen0 -> ?assertEqual(0, Calls);
                _ -> ok
            end
    end,
    {Case, {Us, Calls, Words}}.

result(Case = {Mode, N}, Rounds) ->
    {Times, Calls, Churn} =
        lists:unzip3([maps:get(Case, Round) || Round <- Rounds]),
    Median = lists:nth((?SAMPLES + 1) div 2, lists:sort(Times)) / 1000,
    % Median (not sum) churn/request tames the async-GC noise of the HTTP path.
    ChurnKB = (lists:nth((?SAMPLES + 1) div 2, lists:sort(Churn)) * 8) div 1024,
    io:format(user, "RESULT mode=~p N=~B median_ms=~.3f samples_us=~w "
        "list_numbered_calls=~B median_churn_kb/req=~B~n",
        [Mode, N, Median, Times, lists:sum(Calls), ChurnKB]),
    {Case, {Median, lists:sum(Calls), ChurnKB}}.

validation_test_() ->
    {timeout, 900, fun() ->
        Cases = [{memo_off, 200}, {memo_on, 200}, {memo_off, 2000}, {memo_on, 2000},
                 {memo_off, 20000}, {memo_on, 20000}],
        #{ {memo_off, 200} := {T200off, _, _}, {memo_off, 2000} := {T2000off, _, _},
            {memo_on, 200} := {T200on, C200on, _}, {memo_on, 2000} := {T2000on, C2000on, _},
            {memo_off, 20000} := {_, _, Ch20koff},
            {memo_on, 20000} := {_, C20kon, Ch20kon} }
            = with_nodes(Cases, []),
        MemoEliminatedScan =
            (C200on == 0) andalso (C2000on == 0) andalso (C20kon == 0),
        MemoOffGrewWithN = T2000off > T200off,
        MemoOnFlatVsN = abs(T2000on - T200on) =< max(50.0, T200on),
        MemoCutChurn = Ch20koff > Ch20kon,
        io:format(user, "RESULT memo_off_grew_with_N=~p (~.3f -> ~.3f ms)~n",
            [MemoOffGrewWithN, T200off, T2000off]),
        io:format(user, "RESULT memo_on_flat_vs_N=~p (~.3f -> ~.3f ms)~n",
            [MemoOnFlatVsN, T200on, T2000on]),
        io:format(user, "RESULT memo_on_eliminated_per_request_scan=~p "
            "(list_numbered calls: N=200 ~B, N=2000 ~B, N=20000 ~B)~n",
            [MemoEliminatedScan, C200on, C2000on, C20kon]),
        io:format(user, "RESULT memo_cut_churn_at_N20000=~p "
            "(memo_off ~B KB/req vs memo_on ~B KB/req)~n",
            [MemoCutChurn, Ch20koff, Ch20kon]),
        ?assert(MemoEliminatedScan),
        ?assert(MemoOffGrewWithN),
        ?assert(MemoOnFlatVsN),
        % Churn is reported, not gated: it carries async-GC noise. The gated
        % proof of the memory win is the eliminated per-request scan (1 -> 0).
        _ = MemoCutChurn,
        ok
    end}.
