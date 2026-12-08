%%% @doc Cache management for the bundler device. This module handles caching
%%% of data items and bundle state for crash recovery.
%%%
%%% Pseudopath structure:
%%%   ~bundler@1.0/item/{DataItemID}/bundle -> TXID | <<>>
%%%   ~bundler@1.0/tx/{TXID}/status -> <<"posted">> | <<"complete">>
%%%
%%% Recovery flow:
%%%   1. Load unbundled items (where bundle = <<>>) back into dev_bundler queue
%%%   2. Load TX states and reconstruct in-progress bundler bundles
%%%   3. Enqueue appropriate tasks based on status
-module(dev_bundler_cache).
-export([
    write_item/2,
    write_tx/3,
    complete_tx/2,
    load_bundle_states/1,
    load_tx/2,
    load_items/2,
    load_items/4,
    load_items/5,
    list_item_ids/1,
    item_state/2,
    spent/2,
    spent/3,
    spend/4,
    balance/2,
    balances/1,
    charge/6,
    refund/6,
    paid/2,
    credit/4
]).
-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(BUNDLER_PREFIX, <<"~bundler@1.0">>).

%%% Data Item operations

item_id(Item, Opts) when is_map(Item) ->
    hb_message:id(Item, signed, Opts).

%% @doc Write a data item to cache and create its bundler pseudopath.
write_item(Item, Opts) when is_map(Item) ->
    % Write the actual item to cache
    {ok, _} = hb_cache:write(Item, Opts),
    % Use the committed (structured) item for path generation
    Path = item_path(Item, Opts),
    % Create pseudopath with empty bundle reference
    write_pseudopath(Path, <<>>, Opts).

%% @doc Link a data item to a bundle TX.
link_item_to_tx(Item, TX, Opts) when is_map(Item) and is_map(TX) ->
    Path = item_path(Item, Opts),
    TXID = tx_id(TX, Opts),
    write_pseudopath(Path, TXID, Opts).

%% @doc Get the bundle TXID for a data item, or <<>> if not bundled.
get_item_bundle(Item, Opts) when is_map(Item) ->
    Path = item_path(Item, Opts),
    case read_pseudopath(Path, Opts) of
        {ok, Value} -> Value;
        not_found -> not_found
    end.

%% @doc Construct the pseudopath for an item's bundle reference.
%% Item should be a structured message.
item_path(Item, Opts) when is_map(Item) ->
    item_path(item_id(Item, Opts), Opts);
item_path(ItemID, _Opts) when is_binary(ItemID) ->
    hb_path:to_binary([
        ?BUNDLER_PREFIX,
        <<"item">>,
        ItemID,
        <<"bundle">>
    ]).

%%% TX/Bundle operations

tx_id(TX, _Opts) when is_binary(TX) ->
    TX;
tx_id(TX, Opts) when is_map(TX) ->
    hb_message:id(TX, signed, Opts).

write_tx(TX, Items, Opts) when is_map(TX) ->
    {ok, _} = hb_cache:write(TX, Opts),
    ok = write_pseudopath(posted_at_path(tx_id(TX, Opts)),
        integer_to_binary(erlang:system_time(second)), Opts),
    set_tx_status(TX, <<"posted">>, Opts),
    lists:foreach(
        fun(Item) ->
            ok = link_item_to_tx(Item, TX, Opts)
        end,
        Items
    ),
    ok.

%% @doc Mark a bundle seeded, and when: a caller that re-posts items unmined
%% after a timeout counts it from here, not from when the item was queued.
complete_tx(TX, Opts) ->
    ok = write_pseudopath(seeded_at_path(tx_id(TX, Opts)),
        integer_to_binary(erlang:system_time(second)), Opts),
    set_tx_status(TX, <<"complete">>, Opts).

%% @doc Where the bundler is with an item: `queued' (in no posted bundle yet),
%% `{posted, PostedAt}' (its bundle's transaction is posted, chunks still
%% seeding), `{complete, SeededAt}' or `not_found'. Times are seconds; 0 for
%% a bundle written before they were recorded.
item_state(ItemID, Opts) ->
    case read_pseudopath(item_path(ItemID, Opts), Opts) of
        not_found -> not_found;
        {ok, <<>>} -> queued;
        {ok, TXID} ->
            case get_tx_status(TXID, Opts) of
                <<"complete">> -> {complete, seconds(seeded_at_path(TXID), Opts)};
                _ -> {posted, seconds(posted_at_path(TXID), Opts)}
            end
    end.

seeded_at_path(TXID) ->
    hb_path:to_binary([?BUNDLER_PREFIX, <<"tx">>, TXID, <<"seeded-at">>]).

posted_at_path(TXID) ->
    hb_path:to_binary([?BUNDLER_PREFIX, <<"tx">>, TXID, <<"posted-at">>]).

seconds(Path, Opts) ->
    case read_pseudopath(Path, Opts) of
        {ok, At} -> binary_to_integer(At);
        not_found -> 0
    end.

%%% Spend: bundled bytes taken per signer per UTC day.

spend_path(Day) -> hb_path:to_binary([?BUNDLER_PREFIX, <<"spend">>, Day]).
spend_path(Day, Signer) -> hb_path:to_binary([?BUNDLER_PREFIX, <<"spend">>, Day, Signer]).

%% @doc The bytes counted against `Signer' on `Day'.
spent(Day, Signer, Opts) ->
    case read_pseudopath(spend_path(Day, Signer), Opts) of
        {ok, Bytes} -> binary_to_integer(Bytes);
        not_found -> 0
    end.

%% @doc Every signer's bytes on `Day', as `[{Signer, Bytes}]'.
spent(Day, Opts) ->
    [ {Signer, spent(Day, Signer, Opts)} || Signer <- hb_cache:list(spend_path(Day), Opts) ].

%% @doc Set `Signer''s count for `Day'. Only the bundler server calls this.
spend(Day, Signer, Bytes, Opts) ->
    write_pseudopath(spend_path(Day, Signer), integer_to_binary(Bytes), Opts).

%%% Ledger: each signer's balance in winston, the transfers credited, and
%%% the items paid for. A charge or a credit is one write of every row it
%%% changes, so a crash keeps all of it or none: a transfer is never credited
%%% twice, and an item is never charged twice. A signed item stays public,
%%% so anyone can post it again years later.

balance_path(Signer) -> hb_path:to_binary([?BUNDLER_PREFIX, <<"balance">>, Signer]).
credited_path(TXID) -> hb_path:to_binary([?BUNDLER_PREFIX, <<"credit">>, TXID]).
paid_path(ItemID) -> hb_path:to_binary([?BUNDLER_PREFIX, <<"paid">>, ItemID]).

%% @doc Whether item `ItemID' has been paid for. A refunded item has not.
paid(ItemID, Opts) ->
    case read_pseudopath(paid_path(ItemID), Opts) of
        {ok, <<>>} -> false;
        {ok, _} -> true;
        not_found -> false
    end.

%% @doc A signer's balance in winston; 0 for one never credited.
balance(Signer, Opts) ->
    case read_pseudopath(balance_path(Signer), Opts) of
        {ok, W} -> binary_to_integer(W);
        not_found -> 0
    end.

%% @doc Every signer with a balance, as `[{Signer, Winston}]'.
balances(Opts) ->
    [ {S, balance(S, Opts)} || S <- hb_cache:list(hb_path:to_binary([?BUNDLER_PREFIX, <<"balance">>]), Opts) ].

%% @doc Charge `Price' winston to `Signer' for item `ItemID', and count
%% `Size' bytes against it on `Day': `ok'; `already' for an item paid for
%% before, however long ago; or `{unpaid, Balance, Price}'. Only `ok' changes
%% anything. Only the bundler's ledger process calls this.
charge(Signer, ItemID, Price, Day, Size, Opts) ->
    case paid(ItemID, Opts) of
        true -> already;
        false ->
            Balance = balance(Signer, Opts),
            case Balance >= Price of
                false -> {unpaid, Balance, Price};
                true ->
                    write_rows(#{
                        balance_path(Signer) => integer_to_binary(Balance - Price),
                        spend_path(Day, Signer) => integer_to_binary(spent(Day, Signer, Opts) + Size),
                        paid_path(ItemID) => Signer
                    }, Opts)
            end
    end.

%% @doc Undo `charge/6' for an item the bundler did not take (its cache write
%% failed): `ok', or `not_paid' with nothing changed. A re-post is then
%% charged afresh. Only the bundler's ledger process calls this.
refund(Signer, ItemID, Price, Day, Size, Opts) ->
    case paid(ItemID, Opts) of
        false -> not_paid;
        true ->
            write_rows(#{
                balance_path(Signer) => integer_to_binary(balance(Signer, Opts) + Price),
                spend_path(Day, Signer) => integer_to_binary(max(0, spent(Day, Signer, Opts) - Size)),
                paid_path(ItemID) => <<>>
            }, Opts)
    end.

%% @doc Credit `Winston' to `Signer' for transfer `TXID', once: `ok', or
%% `already'. Only the bundler's ledger process calls this.
credit(TXID, Signer, Winston, Opts) ->
    case read_pseudopath(credited_path(TXID), Opts) of
        {ok, _} -> already;
        not_found ->
            write_rows(#{
                balance_path(Signer) => integer_to_binary(balance(Signer, Opts) + Winston),
                credited_path(TXID) => Signer
            }, Opts)
    end.

write_rows(Rows, Opts) ->
    hb_store:write(hb_opts:get(store, no_viable_store, Opts), Rows, Opts).

%% @doc Set the status of a bundle TX.
set_tx_status(TX, Status, Opts) ->
    Path = tx_path(TX, Opts),
    ?event(debug_bundler, {set_tx_status, {path, Path}, {status, Status}}),
    write_pseudopath(Path, Status, Opts).

%% @doc Get the status of a bundle TX.
get_tx_status(TX, Opts) ->
    Path = tx_path(TX, Opts),
    case read_pseudopath(Path, Opts) of
        {ok, Value} -> Value;
        not_found -> not_found
    end.

%% @doc Construct the pseudopath for a TX's status.
%% TXID should already be encoded (base64 string).
tx_path(TX, Opts) ->
    hb_path:to_binary([
        ?BUNDLER_PREFIX,
        <<"tx">>,
        tx_id(TX, Opts),
        <<"status">>
    ]).

%%% Recovery operations

%% @doc Load all bundle TX states from cache.
%% Returns list of {TXID, Status} tuples.
load_bundle_states(Opts) ->
    TXRootPath = hb_path:to_binary([?BUNDLER_PREFIX, <<"tx">>]),
    % List all TX IDs
    TXIDs = case hb_cache:list(TXRootPath, Opts) of
        [] -> [];
        List -> List
    end,
    % Load status for each TX
    lists:filtermap(
        fun(TXID) ->
            % TXIDStr is already the base64-encoded ID we need
            case get_tx_status(TXID, Opts) of
                not_found -> false;
                <<>> -> false; % Empty status, ignore
                <<"complete">> -> false; % Skip completed bundles
                Status ->
                    ?event(
                        debug_bundler,
                        {loaded_tx_state,
                            {id, {string, TXID}},
                            {status, Status}
                        }
                    ),
                    {true, {TXID, Status}}
            end
        end,
        TXIDs
    ).

%% @doc Load a TX from cache by its ID.
load_tx(TXID, Opts) ->
    ?event(debug_bundler, {load_tx, {tx_id, {explicit, TXID}}}),
    case hb_cache:read(TXID, Opts) of
        {ok, TX} ->
            ?event(debug_bundler, {loaded_tx, {tx_id, {explicit, TXID}}}),
            hb_cache:ensure_all_loaded(TX, Opts);
        _ ->
            ?event(error, {failed_to_load_tx, {tx_id, {explicit, TXID}}}),
            not_found
    end.


%%% Helper functions

%% @doc Write a value to a pseudopath.
write_pseudopath(Path, Value, Opts) ->
    Store = hb_opts:get(store, no_viable_store, Opts),
    hb_store:write(Store, #{ Path => Value }, Opts).

%% @doc Read a value from a pseudopath.
read_pseudopath(Path, Opts) ->
    Store = hb_opts:get(store, no_viable_store, Opts),
    case hb_store:read(Store, Path, Opts) of
        {ok, Value} -> {ok, Value};
        _ -> not_found
    end.

%% @doc List all cached bundler item IDs.
list_item_ids(Opts) ->
    ItemsPath = hb_path:to_binary([?BUNDLER_PREFIX, <<"item">>]),
    case hb_cache:list(ItemsPath, Opts) of
        [] -> [];
        List -> List
    end.

%% @doc Load all items whose bundle pseudopath matches BundleID.
load_items(BundleID, Opts) ->
    load_items(
        BundleID,
        Opts,
        fun(_ItemID, _Item) -> ok end,
        fun(_ItemID) -> ok end
    ).

%% @doc Load all items whose bundle pseudopath matches BundleID and invoke callbacks.
load_items(BundleID, Opts, OnLoaded, OnFailed) ->
    load_items(BundleID, list_item_ids(Opts), Opts, OnLoaded, OnFailed).

%% @doc Load the given items whose bundle pseudopath matches BundleID and invoke
%% callbacks.
load_items(BundleID, ItemIDs, Opts, OnLoaded, OnFailed) ->
    lists:filtermap(
        fun(ItemID) ->
            BundlePath = item_path(ItemID, Opts),
            case read_pseudopath(BundlePath, Opts) of
                {ok, BundleID} ->
                    case hb_cache:read(ItemID, Opts) of
                        {ok, Item} ->
                            FullyLoadedItem = hb_cache:ensure_all_loaded(Item, Opts),
                            OnLoaded(ItemID, FullyLoadedItem),
                            {true, FullyLoadedItem};
                        _ ->
                            OnFailed(ItemID),
                            false
                    end;
                _ ->
                    false
            end
        end,
        ItemIDs
    ).

%%% Tests

basic_cache_test() ->
    Opts = #{<<"store">> => hb_test_utils:test_store()},
    Item = new_data_item(1, 10, Opts),
    ok = write_item(Item, Opts),
    ItemID = item_id(Item, Opts),
    ?assertEqual(<<>>, get_item_bundle(Item, Opts)),
    ?assertEqual(queued, item_state(ItemID, Opts)),
    TX = new_tx(1, Opts),
    ok = write_tx(TX, [Item], Opts),
    TXID = tx_id(TX, Opts),
    ?assertEqual(TXID, get_item_bundle(Item, Opts)),
    ?assertEqual(<<"posted">>, get_tx_status(TX, Opts)),
    ?assertMatch({posted, _}, item_state(ItemID, Opts)),
    Before = erlang:system_time(second),
    ok = complete_tx(TX, Opts),
    ?assertEqual(<<"complete">>, get_tx_status(TX, Opts)),
    {complete, SeededAt} = item_state(ItemID, Opts),
    ?assert(SeededAt >= Before),
    ?assertEqual(not_found,
        item_state(hb_util:human_id(crypto:strong_rand_bytes(32)), Opts)),
    ?assertEqual(TX, read_cache(TXID, <<"tx@1.0">>, Opts)),
    ?assertEqual(Item, read_cache(ItemID, <<"ans104@1.0">>, Opts)),
    ok.

%% @doc A balance starts at nothing, is credited once per transfer, and a
%% charge it cannot cover changes nothing. An item is charged once, ever; a
%% refund puts back its price and bytes, and it can be charged again.
ledger_test() ->
    Opts = #{<<"store">> => [hb_test_utils:test_store(hb_store_lmdb)]},
    S = hb_util:human_id(crypto:strong_rand_bytes(32)),
    [I1, I2, I3] = [ hb_util:human_id(crypto:strong_rand_bytes(32)) || _ <- [1, 2, 3] ],
    Day = <<"2026-12-04">>,
    ?assertEqual({unpaid, 0, 1}, charge(S, I1, 1, Day, 10, Opts)),
    ?assertNot(paid(I1, Opts)),
    ok = credit(<<"t1">>, S, 1000, Opts),
    ?assertEqual(already, credit(<<"t1">>, S, 1000, Opts)),
    ok = charge(S, I1, 400, Day, 10, Opts),
    ?assert(paid(I1, Opts)),
    ?assertEqual(600, balance(S, Opts)),
    ?assertEqual(10, spent(Day, S, Opts)),
    % The same item again, by anyone, on any day: nothing changes.
    ?assertEqual(already, charge(S, I1, 400, Day, 10, Opts)),
    ?assertEqual(already, charge(<<"other">>, I1, 1, <<"2027-01-01">>, 10, Opts)),
    ?assertEqual(600, balance(S, Opts)),
    ?assertEqual(10, spent(Day, S, Opts)),
    ?assertEqual({unpaid, 600, 700}, charge(S, I2, 700, Day, 10, Opts)),
    ?assertEqual(600, balance(S, Opts)),
    ?assertEqual(10, spent(Day, S, Opts)),
    % A refund puts it all back, once; then the item is charged afresh.
    ok = charge(S, I3, 100, Day, 5, Opts),
    ok = refund(S, I3, 100, Day, 5, Opts),
    ?assertEqual(not_paid, refund(S, I3, 100, Day, 5, Opts)),
    ?assertNot(paid(I3, Opts)),
    ?assertEqual(600, balance(S, Opts)),
    ?assertEqual(10, spent(Day, S, Opts)),
    ok = charge(S, I3, 100, Day, 5, Opts),
    ?assertEqual(500, balance(S, Opts)),
    ?assertEqual([{S, 500}], balances(Opts)).

load_unbundled_items_test() ->
    Opts = #{<<"store">> => hb_test_utils:test_store()},
    Item1 = new_data_item(1, <<"data1">>, Opts),
    Item2 = new_data_item(2, <<"data2">>, Opts),
    Item3 = new_data_item(3, <<"data3">>, Opts),
    ok = write_item(Item1, Opts),
    ok = write_item(Item2, Opts),
    ok = write_item(Item3, Opts),
    TX = new_tx(1, Opts),
    % Link item2 to a bundle, leave others unbundled
    ok = write_tx(TX, [Item2], Opts),
    % Load unbundled items
    UnbundledItems1 = load_items(<<>>, Opts),
    UnbundledItems2 = [
        hb_message:with_commitments(
            #{ <<"commitment-device">> => <<"ans104@1.0">> },
            Item, Opts) || Item <- UnbundledItems1
        ],
    UnbundledItems3 = lists:sort(UnbundledItems2),
    ?event(debug_test, {unbundled_items, UnbundledItems3}),
    ?assertEqual(lists:sort([Item1, Item3]), UnbundledItems3),
    ok.

recovered_items_relink_to_original_bundle_path_test() ->
    Opts = #{<<"store">> => hb_test_utils:test_store()},
    Item = new_data_item(1, <<"data1">>, Opts),
    ok = write_item(Item, Opts),
    [RecoveredItem] = load_items(<<>>, Opts),
    TX = new_tx(1, Opts),
    ok = write_tx(TX, [RecoveredItem], Opts),
    ?assertEqual(tx_id(TX, Opts), get_item_bundle(Item, Opts)),
    ?assertEqual([], load_items(<<>>, Opts)),
    ok.

load_bundle_states_test() ->
    Opts = #{<<"store">> => hb_test_utils:test_store()},
    TX1 = new_tx(1, Opts),
    TX2 = new_tx(2, Opts),
    TX3 = new_tx(3, Opts),    
    ok = set_tx_status(TX1, <<"posted">>, Opts),
    ok = set_tx_status(TX2, <<"complete">>, Opts),
    ok = set_tx_status(TX3, <<"posted">>, Opts),
    States = load_bundle_states(Opts),
    ?event(debug_test, {bundle_states, States}),
    % Only non-complete states are loaded
    ?assertEqual(2, length(States)),
    % Verify content
    StatesMap = maps:from_list(States),
    ?assertEqual(<<"posted">>, maps:get(tx_id(TX1, Opts), StatesMap)),
    ?assertEqual(<<"posted">>, maps:get(tx_id(TX3, Opts), StatesMap)),
    ok.

load_bundled_items_test() ->
    Opts = #{<<"store">> => hb_test_utils:test_store()},
    Item1 = new_data_item(1, <<"data1">>, Opts),
    Item2 = new_data_item(2, <<"data2">>, Opts),
    Item3 = new_data_item(3, <<"data3">>, Opts),
    ok = write_item(Item1, Opts),
    ok = write_item(Item2, Opts),
    ok = write_item(Item3, Opts),
    TX1 = new_tx(1, Opts),
    TX2 = new_tx(2, Opts),
    ok = write_tx(TX1, [Item1, Item2], Opts),
    ok = write_tx(TX2, [Item3], Opts),
    % Load items for bundle 1
    Bundle1Items1 = load_items(tx_id(TX1, Opts), Opts),
    Bundle1Items2 = [
        hb_message:with_commitments(
            #{ <<"commitment-device">> => <<"ans104@1.0">> },
            Item, Opts) || Item <- Bundle1Items1
        ],
    Bundle1Items3 = lists:sort(Bundle1Items2),
    ?assertEqual(lists:sort([Item1, Item2]), Bundle1Items3),
    % Load items for bundle 2
    Bundle2Items1 = load_items(tx_id(TX2, Opts), Opts),
    Bundle2Items2 = [
        hb_message:with_commitments(
            #{ <<"commitment-device">> => <<"ans104@1.0">> },
            Item, Opts) || Item <- Bundle2Items1
        ],
    Bundle2Items3 = lists:sort(Bundle2Items2),
    ?assertEqual(lists:sort([Item3]), Bundle2Items3),
    ok.

%% @doc That when posting a bundle to the bundler all items in the bundle
%% are accessible via optimistic cache. The bundle has the following structure:
%%   L2Bundle (bundle)
%%     L3Item  (leaf)
%%     L3Bundle  (nested bundle)
%%       L4IItem1 (leaf)
%%       L4IItem2 (leaf)
bundler_optimistic_cache_test() ->
    Wallet = ar_wallet:new(),
    L3Item = ar_bundles:sign_item(
        #tx{ data = <<"l3item">>, tags = [{<<"idx">>, <<"1">>}] },
        Wallet
    ),
    L4Item1 = ar_bundles:sign_item(
        #tx{ data = <<"l4item1">>, tags = [{<<"idx">>, <<"2.1">>}] },
        Wallet
    ),
    L4Item2 = ar_bundles:sign_item(
        #tx{ data = <<"l4item2">>, tags = [{<<"idx">>, <<"2.2">>}] },
        Wallet 
    ),
    % L3Bundle is itself a bundle wrapping the two L4 leaves.
    {undefined, L3BundlePayload} = ar_bundles:serialize_bundle(
        list, [L4Item1, L4Item2], false),
    L3Bundle = ar_bundles:sign_item(
        #tx{
            data = L3BundlePayload,
            tags = [
                {<<"Bundle-Format">>, <<"binary">>},
                {<<"Bundle-Version">>, <<"2.0.0">>},
                {<<"idx">>, <<"2">>}
            ]
        },
        Wallet 
    ),
    {undefined, L2BundlePayload} = ar_bundles:serialize_bundle(
        list, [L3Item, L3Bundle], false),
    L2Bundle = ar_bundles:sign_item(
        #tx{
            data = L2BundlePayload,
            tags = [
                {<<"Bundle-Format">>, <<"binary">>},
                {<<"Bundle-Version">>, <<"2.0.0">>}
            ]
        },
        Wallet 
    ),
    % Compute signed IDs for all items before posting.
    L2BundleID = hb_util:encode(ar_bundles:id(L2Bundle, signed)),
    L3ItemID   = hb_util:encode(ar_bundles:id(L3Item,   signed)),
    L3BundleID = hb_util:encode(ar_bundles:id(L3Bundle, signed)),
    L4Item1ID  = hb_util:encode(ar_bundles:id(L4Item1,  signed)),
    L4Item2ID  = hb_util:encode(ar_bundles:id(L4Item2,  signed)),
    % Start a real node with LMDB and POST the serialized bundle wrapper over HTTP.
    Node = hb_http_server:start_node(#{
        <<"bundler-accept">> => <<"anyone">>,
        <<"priv-wallet">> => Wallet,
        <<"store">> => hb_test_utils:test_store(hb_store_lmdb)
    }),
    StructuredBundle = hb_message:convert(
        L2Bundle,
        <<"structured@1.0">>,
        <<"ans104@1.0">>,
        #{}
    ),
    ?assertMatch({ok, _}, hb_http:post(
        Node,
        #{
            <<"path">> => <<"/~bundler@1.0/tx">>,
            <<"bundler-subject">> => <<"body">>,
            <<"body">> => StructuredBundle
        },
        #{}
    )),
    % Every item at every nesting level must be independently readable
    % via a bare GET /ID — the real user-facing access pattern.
    AllItems = [
        {l2bundle, L2BundleID},
        {l3item,   L3ItemID},
        {l3bundle, L3BundleID},
        {l4item1,  L4Item1ID},
        {l4item2,  L4Item2ID}
    ],
    lists:foreach(
        fun({Label, ExpectedID}) ->
            {ok, Msg} = hb_http:get(
                Node, #{ <<"path">> => <<"/", ExpectedID/binary>> }, #{}),
            ?event(debug_test, {item_result,
                {label, Label}, {expected_id, ExpectedID}, {msg, Msg}}),
            ?assert(hb_message:verify(Msg)),
            ?assertEqual(ExpectedID, hb_message:id(Msg, signed))
        end,
        AllItems
    ),
    ok.

new_data_item(Index, SizeOrData, Opts) ->
    Data = case is_binary(SizeOrData) of
        true -> SizeOrData;
        false -> rand:bytes(SizeOrData)
    end,
    Tag = <<"tag", (integer_to_binary(Index))/binary>>,
    Value = <<"value", (integer_to_binary(Index))/binary>>,
    Item = ar_bundles:sign_item(
        #tx{
            data = Data,
            tags = [{Tag, Value}]
        },
        hb:wallet()
    ),
    hb_message:convert(Item, <<"structured@1.0">>, <<"ans104@1.0">>, Opts).

new_tx(Index, Opts) ->
    Tag = <<"tag", (integer_to_binary(Index))/binary>>,
    Value = <<"value", (integer_to_binary(Index))/binary>>,
    TX = ar_tx:sign(#tx{
        format = 2,
        tags = [{Tag, Value} ]
    }, hb:wallet()),
    hb_message:convert(TX, <<"structured@1.0">>, <<"tx@1.0">>, Opts).

read_cache(ID, Device, Opts) ->
    {ok, Resolved} = hb_ao:resolve(#{ <<"path">> => ID }, Opts),
    Loaded = hb_cache:ensure_all_loaded(Resolved, Opts),
    hb_message:with_commitments(
        #{ <<"commitment-device">> => Device }, Loaded, Opts).
