%%% @doc A device that offers a bundling service for HyperBEAM users and other
%%% devices/nodes.
%%%
%%% The role of a bundler in the Arweave ecosystem is to create a single nested
%%% transaction that contains multiple data items. Because an extremely large
%%% number of items can be written to the network using only one transaction
%%% (max 2^256 bytes of combined data and headers), they allow the network to
%%% scale to without practical limits.
%%%
%%% When users post to the `~bundler@1.0' device, their request is written to
%%% the node's internal cache, and added to a queue of requests to be bundled.
%%% Once the queue reaches the node-operator's desired size, it is automatically
%%% bundled into one transaction, signed and dispatched to the network. Writing
%%% the message to the cache before transmission ensures that the message is
%%% available for reading instantly (`optimistically'), even before the
%%% transaction is dispatched.
%%%
%%% By default (`bundler-accept: anyone') the endpoint takes every item at
%%% the node's expense and keeps no ledger, for a node that charges through a
%%% payment device. `bundler-accept: funded' opens it to anyone who paid:
%%% each payer spends a balance it funded (below), so a stranger with no
%%% balance is refused 402 with nothing cached or queued, and costs the
%%% operator nothing.
%%%
%%% `bundler-key-location' names the keyfile of the wallet that signs and pays
%%% for every bundle (one wallet for all of an operator's nodes, say); unset,
%%% the node's own key does. A file that cannot be read stops the bundler: it
%%% never falls back to another wallet, so it never spends one nobody funded.
%%% The items keep their own signers.
%%%
%%% A bundle is priced by the 256 KiB chunks its data spans. A queue that the
%%% next item would take past `bundler-max-size' is dispatched first, header
%%% included, so a max size of N chunks never pays for N+1.
%%%
%%% One bundler can serve any number of nodes: they post their signed items
%%% to its `item' key. An item is taken and paid for once, ever: one the
%%% bundler has taken before (queued, in a bundle, or long since bundled) is
%%% answered as taken, charging nothing and queued no second time. A signed
%%% item is public once it is on Arweave, so anyone can post it again; a
%%% repeat never spends anyone's balance.
%%%
%%% With `funded', an item is paid for by the signer of the request that
%%% carried it in a `bundler-subject' key, when that request is signed: a
%%% node posting its users' items (`arweave@2.9' signs that request with the
%%% node's wallet). Otherwise the item's own signer pays. A payer spends only
%%% what it paid in. A balance is credited by an Arweave transfer to the bundler
%%% wallet tagged `Bundler-Credit: <payer address>', once it is mined
%%% `bundler-credit-confirmations' deep (default 3). Payment is AR only, the
%%% currency bundles are paid in. A transfer credits its amount less
%%% `bundler-fee-percent' (default 0), which the operator keeps: the fee is
%%% taken once, at deposit, as Turbo takes its own. A balance is charged at admission
%%% with the item's share of a 256 KiB chunk at the current price
%%% (bundled bytes x chunk price / 262144, rounded up). An item its payer
%%% cannot pay for is refused 402, and the sender goes on to its next
%%% bundler (`bundler-ans104' may list several). A share by bytes is
%%% the item's real cost: the dispatch timer posts a bundle whether or not
%%% the item comes, so the floor of an under-filled bundle is the operator's
%%% and no sender can raise it; the fee pays for it. The `spend' key reports
%%% the fee, the total the bundler owes in balances, and each payer's
%%% balance and its bytes for the day.
%%%
%%% `balance' gives one address's balance with the terms it is funded on (the
%%% wallet, the tag, the fee, the depth, the price), so a sender learns how to
%%% pay from the bundler itself. `topup' is the sender's side: its node pays a
%%% bundler from the node's own wallet, on a request only the operator can
%%% make.
-module(dev_bundler).
-device_libraries([lib_meta, lib_process]).
-export([device_info/1, tx/3, item/3, spend/3, ensure_server/1]).
-export([balance/3, topup/3]).
-export([turbo_tx/3, turbo_account/3, turbo_price/3, turbo_info/3]).
-export([price/2, credit/4, credits/3]).
-export([get_state/0, get_state/1]).

-include("include/hb.hrl").
-include("include/dev_bundler.hrl").
-include_lib("eunit/include/eunit.hrl").

%%% Default options.
-define(DEFAULT_MAX_SIZE, 100_000_000). % 100 MB.
-define(DEFAULT_MAX_IDLE_TIME, 300_000). % 5 minutes.
-define(DEFAULT_BUNDLER_MAX_DISPATCH_TIMEOUT, 30_000). % 30 seconds.
-define(DEFAULT_MAX_ITEMS, 1000).
%% The tag on a transfer to the bundler wallet that names the address credited.
-define(CREDIT_TAG, <<"Bundler-Credit">>).
%% Turbo's tag for the same, which its SDK's top-up sets.
-define(TURBO_CREDIT_TAG, <<"Turbo-Credit-Destination-Address">>).
%% The signed type of an operator's top-up request.
-define(TOPUP_TYPE, <<"bundler-topup">>).
%% The path of a node's bundler device.
-define(SELF_BUNDLER, <<"~bundler@1.0">>).

%%% Public interface.

%% @doc Export `tx', `item', `spend', `balance' and `topup' as keys; the
%% server functions are not keys.
device_info(_) ->
    #{ exports => [<<"tx">>, <<"item">>, <<"spend">>, <<"balance">>, <<"topup">>,
        <<"turbo-tx">>, <<"turbo-account">>, <<"turbo-price">>, <<"turbo-info">>] }.

%% @doc An alias for `item/3'.
-spec tx(#{ _ => _ }, #{ _ => _ }, #{ _ => _ }) ->
    {ok, #{ id := binary(), timestamp := integer(), _ => _ }}
    | {error, #{ _ => _ }}.
tx(Base, Req, Opts) ->
    item(Base, Req, Opts).

%% @doc Implements an `up.arweave.net'-compatible endpoint for
%% bundling messages.
-spec item(
    #{ _ => _ },
    #{ 'bundler-subject' => binary(), _ => _ },
    #{ _ => _ }
) ->
    {ok, #{ id := binary(), timestamp := integer(), _ => _ }}
    | {error, #{ _ => _ }}.
item(_Base, Req, Opts) ->
    ItemToProcess =
        case hb_maps:find(<<"bundler-subject">>, Req, Opts) of
            {ok, SubjectKey} -> hb_maps:get(SubjectKey, Req, Req, Opts);
            error -> Req
        end,
    % The server polls for credits, so it runs before anyone is funded.
    ensure_server(Opts),
    Payer = payer(Req, ItemToProcess, Opts),
    case funded(Payer, Opts) of
        {false, Unpaid} -> unpaid(Unpaid, <<"0 winston">>, Opts);
        true ->
            case verify_message(ItemToProcess, Opts) of
                {ok, Item} -> admit(Item, Payer, Req, Opts);
                {error, Reason} ->
                    {error, #{
                        <<"status">> => 400,
                        <<"error">> => <<"invalid-item">>,
                        <<"details">> => error_to_bin(Reason)
                    }}
            end
    end.

%% Who pays for an item under `funded': the signer of the request that
%% carried it in a `bundler-subject' key, once that request's signatures
%% verify (as it arrived over HTTP: the resolved request no longer does);
%% else the item's own signer. A request whose signatures do not
%% verify names nobody, so its item is paid for by its own signer.
%% Unused under `anyone', which keeps no ledger.
payer(Req, Item, Opts) ->
    case anyone(Opts) orelse Req =:= Item of
        true -> signer(Item, Opts);
        false ->
            % The request as it was signed, before the node resolved it.
            Signed = hb_private:get(<<"http-request">>, Req, Req, Opts),
            case addresses(hb_message:signers(Signed, Opts)) of
                [Payer | _] ->
                    case verified(Signed, Opts) of
                        true -> Payer;
                        false -> signer(Item, Opts)
                    end;
                [] -> signer(Item, Opts)
            end
    end.

verified(Msg, Opts) ->
    try hb_message:verify(Msg, signers, Opts) catch _:_ -> false end.

%% @doc Where this node's bundler is with an item (`dev_bundler_cache'):
%% `queued', `{posted, PostedAt}', `{complete, SeededAt}' or `not_found'. Not a key.
item_state(ItemID, Opts) -> dev_bundler_cache:item_state(ItemID, Opts).

%% Whether an item posted over HTTP is worth verifying and sizing: its payer
%% has a balance (or the node takes `anyone'). This keeps an unfunded payer's
%% item to one store read here, with nothing cached. An item that names no
%% signer goes on to be refused as unsigned.
funded(Payer, Opts) ->
    case anyone(Opts) orelse Payer =:= <<"unknown">> orelse
            dev_bundler_cache:balance(Payer, Opts) > 0 of
        true -> true;
        false -> {false, Payer}
    end.

anyone(Opts) -> hb_opts:get(bundler_accept, <<"anyone">>, Opts) =/= <<"funded">>.

%% A 402 that tells the sender how to pay.
unpaid(Signer, Balance, Price, Opts) ->
    unpaid(Signer, <<(integer_to_binary(Balance))/binary, " winston; this item costs ",
        (integer_to_binary(Price))/binary>>, Opts).
unpaid(Signer, Shortfall, Opts) ->
    {error, #{
        <<"status">> => 402,
        <<"error">> => <<"bundler-balance-too-low">>,
        <<"details">> =>
            <<"The bundler balance of ", Signer/binary, " is ", Shortfall/binary,
                ". Fund it with an Arweave transfer to ",
                (wallet_address(Opts))/binary,
                " tagged Bundler-Credit: ", Signer/binary, ".">>
    }}.

%% The Arweave addresses of committers, in any form (`hb_committer:address/1':
%% an address, `did:ar:' or a `uri-did-ar-' label); others name none.
addresses(Committers) ->
    [ A || C <- Committers, {ok, A} <- [hb_committer:address(hb_util:bin(C))] ].

%% @doc Take a verified item for a bundle, once, and paid for by `Payer',
%% once. An item the bundler has taken before is answered as taken, charging
%% nothing and queued no second time, however long ago and by whoever posts
%% it. Otherwise its price is charged to the payer's balance before anything
%% is written; a payer that cannot pay is refused 402.
admit(Item, Payer, Req, Opts) ->
    ItemID = hb_message:id(Item, signed, Opts),
    case held(ItemID, Opts) of
        true -> taken(ItemID);
        false ->
            % Size the item for its bundle before it is written anywhere, so
            % an item that cannot be bundled is refused with nothing cached,
            % indexed or charged.
            BundledSize = bundled_item_size(Item, Opts),
            case charge(Payer, ItemID, BundledSize, Opts) of
                {ok, Price} ->
                    queue_verified(Item, ItemID, Payer, BundledSize, Price, Req, Opts);
                already -> taken(ItemID);
                {unpaid, Balance, Price} -> unpaid(Payer, Balance, Price, Opts);
                {error, Reason} ->
                    {error, #{
                        <<"status">> => 503,
                        <<"error">> => <<"bundler-balance-unreadable">>,
                        <<"details">> => error_to_bin(Reason)
                    }}
            end
    end.

%% An item taken before, answered with a receipt that charges nothing.
taken(ItemID) ->
    {ok, #{
        <<"id">> => ItemID,
        <<"timestamp">> => erlang:system_time(millisecond),
        <<"price">> => 0,
        <<"held">> => true
    }}.

%% Whether the bundler has an item's records: queued, or in a bundle seeding
%% or seeded. Its paid row, which the ledger reads in `charge/4', covers the
%% rest. A state that cannot be read is not held: the ledger still refuses
%% to charge for it twice.
held(ItemID, Opts) ->
    try item_state(ItemID, Opts) of
        not_found -> false;
        _ -> true
    catch _:_ -> false
    end.

%% The address an item is charged to: its first signer's.
signer(Item, Opts) ->
    case addresses(hb_message:signers(Item, Opts)) of
        [Signer | _] -> Signer;
        [] -> <<"unknown">>
    end.

%% @doc An item's price in winston: its share by bytes of a 256 KiB chunk at
%% the current price, rounded up.
price(Size, ChunkPrice) -> (Size * ChunkPrice + ?DATA_CHUNK_SIZE - 1) div ?DATA_CHUNK_SIZE.

%% The current price of one chunk, from the gateway the bundles are priced
%% by, cached for `bundler-price-ttl-ms' (default 10 minutes).
chunk_price(Opts) ->
    TTL = hb_util:int(hb_opts:get(bundler_price_ttl_ms, 600000, Opts)),
    Now = erlang:monotonic_time(millisecond),
    % One price per gateway: nodes in one VM may price by different ones.
    Key = {?MODULE, chunk_price, hb_opts:get(gateway, default, Opts)},
    case persistent_term:get(Key, undefined) of
        {At, Price} when Now - At < TTL -> {ok, Price};
        _ ->
            case hb_ao:resolve(#{ <<"device">> => <<"arweave@2.9">> },
                    #{ <<"path">> => <<"/price">>, <<"size">> => ?DATA_CHUNK_SIZE }, Opts) of
                {ok, P} ->
                    Price = hb_util:int(P),
                    persistent_term:put(Key, {Now, Price}),
                    {ok, Price};
                Error -> {error, {price_unavailable, Error}}
            end
    end.

%% Charge item `ItemID' of `Size' bytes to `Signer': `{ok, Price}', `already'
%% for an item paid for before, `{unpaid, Balance, Price}', or
%% `{error, Reason}' when the price or the balance cannot be read, which
%% refuses the item. A node that takes `anyone' charges through
%% its payment device instead, and keeps no ledger. One process per bundler keeps the ledger,
%% an item at a time, so concurrent posts cannot spend one balance twice; it
%% is not the bundler server, so a post never waits behind a dispatch.
charge(Signer, ItemID, Size, Opts) ->
    case anyone(Opts) orelse chunk_price(Opts) of
        true -> {ok, 0};
        {error, Reason} -> {error, Reason};
        {ok, ChunkPrice} ->
            Price = price(Size, ChunkPrice),
            case ledger(Opts, {charge, Signer, ItemID, Size, Price}) of
                ok -> {ok, Price};
                Other -> Other
            end
    end.

ledger(Opts, Op) ->
    Ref = make_ref(),
    ledger_process(Opts) ! {ledger, Op, self(), Ref},
    receive {ledger, Ref, Result} -> Result
    after 10000 -> {error, ledger_timeout}
    end.

ledger_process(Opts) ->
    % One per store, whoever asks: request and in-process options name
    % different wallets but the same store.
    Name = {bundler_ledger, erlang:phash2(hb_opts:get(store, no_store, Opts))},
    case hb_name:lookup(Name) of
        PID when is_pid(PID) -> PID;
        undefined -> hb_name:singleton(Name, fun() -> ledger_loop(Opts) end)
    end.

ledger_loop(Opts) ->
    receive
        {ledger, Op, From, Ref} ->
            From ! {ledger, Ref, try apply_op(Op, Opts) catch _:Reason -> {error, Reason} end},
            ledger_loop(Opts)
    end.

%% @doc Credit a signer for a transfer, through the ledger: the poller's
%% path, and a test's. Not a key.
credit(TXID, Signer, Winston, Opts) -> ledger(Opts, {credit, TXID, Signer, Winston}).

apply_op({charge, Signer, ItemID, Size, Price}, Opts) ->
    dev_bundler_cache:charge(Signer, ItemID, Price, today(), Size, Opts);
apply_op({refund, Signer, ItemID, Size, Price}, Opts) ->
    dev_bundler_cache:refund(Signer, ItemID, Price, today(), Size, Opts);
apply_op({credit, TXID, Signer, Winston}, Opts) ->
    dev_bundler_cache:credit(TXID, Signer, Winston, Opts).

today() ->
    {{Y, M, D}, _} = calendar:universal_time(),
    iolist_to_binary(io_lib:format("~4..0B-~2..0B-~2..0B", [Y, M, D])).

%% The address of the wallet that pays for bundles, which credits are sent to.
wallet_address(Opts) ->
    hb_util:human_id(ar_wallet:to_address(
        hb_opts:get(priv_wallet, hb:wallet(), server_opts(Opts)))).

%% @doc The bundler's ledger: the wallet credits go to, the fee a deposit
%% pays, what the bundler owes in balances (winston), and per signer its
%% balance in winston and the bytes it was charged for today (or on `day',
%% `YYYY-MM-DD'). Read-only. `signers' is JSON text: a nested list would be
%% answered as a link to it, and a map by address would lose the address's
%% case in header names.
spend(_Base, Req, Opts) ->
    ensure_server(Opts),
    Day =hb_util:bin(hb_maps:get(<<"day">>, Req, today(), Opts)),
    Bytes = maps:from_list(dev_bundler_cache:spent(Day, Opts)),
    Balances = maps:from_list(dev_bundler_cache:balances(Opts)),
    Rows =
        [ #{ <<"signer">> => S, <<"balance">> => maps:get(S, Balances, 0),
             <<"bytes">> => maps:get(S, Bytes, 0) }
        || S <- lists:usort(maps:keys(Bytes) ++ maps:keys(Balances)) ],
    {ok, #{ <<"day">> => Day, <<"wallet">> => wallet_address(Opts),
            <<"fee-percent">> => fee_percent(Opts),
            <<"owed">> => lists:sum(maps:values(Balances)),
            <<"signers">> => hb_json:encode(Rows) }}.

%% @doc One address's balance in winston (`address'), with the terms a
%% balance is funded on: the wallet a credit goes to, the tag that names the
%% address, the fee a deposit pays, how deep a transfer is mined before it
%% counts, and the price of a 256 KiB chunk. Read-only, and open: balances
%% are public on `spend' too. Without `address', the terms alone.
balance(_Base, Req, Opts) ->
    ensure_server(Opts),
    Terms = terms(Opts),
    case hb_maps:get(<<"address">>, Req, not_found, Opts) of
        not_found -> {ok, Terms};
        Address when is_binary(Address), byte_size(Address) == 43 ->
            {ok, Terms#{ <<"address">> => Address,
                <<"balance">> => dev_bundler_cache:balance(Address, Opts) }};
        _ ->
            {error, #{ <<"status">> => 400, <<"error">> => <<"invalid-address">>,
                <<"details">> => <<"`address' is a 43-character Arweave address.">> }}
    end.

terms(Opts) ->
    Terms = #{
        <<"wallet">> => wallet_address(Opts),
        <<"credit-tag">> => ?CREDIT_TAG,
        <<"fee-percent">> => fee_percent(Opts),
        <<"confirmations">> => credit_confirmations(Opts)
    },
    case anyone(Opts) orelse chunk_price(Opts) of
        {ok, ChunkPrice} -> Terms#{ <<"chunk-price">> => ChunkPrice };
        _ -> Terms
    end.

%% @doc Fund a balance on a bundler from this node's own wallet: an Arweave
%% transfer to the bundler's wallet tagged `Bundler-Credit: <for>'. It moves
%% the node's AR, so only the operator may ask, in a request it signed:
%% `type: bundler-topup', `amount' (winston), `from' (the address of the
%% wallet that pays, which must be this node's, so a copy sent to another
%% node of the same operator moves nothing) and `created' (a time later than
%% the last top-up's, so a copy sent again moves nothing). Every value is
%% read from the signed keys alone. Optional: `bundler' (the URL of the node
%% that bundles; by default the first in `bundler-ans104'), `wallet' (the
%% bundler wallet expected: a bundler that names another is refused) and
%% `for' (the address credited; by default this node's, which signs the
%% requests that carry its items to a bundler). The bundler's own `balance'
%% names its wallet and fee; the reply says what was sent and what it will
%% credit once mined.
topup(_Base, Req, Opts) ->
    case lib_meta:is_authorized(?TOPUP_TYPE, operator, Req, Opts) of
        {error, _} ->
            {error, #{ <<"status">> => 403, <<"error">> => <<"not-operator">>,
                <<"details">> => <<"A top-up spends the node's AR: only a request "
                    "the operator signed, of type bundler-topup, is taken.">> }};
        {ok, Signed} ->
            case hb_util:safe_int(hb_maps:get(<<"created">>, Signed, none, Opts)) of
                {ok, _} ->
                    lib_meta:ratcheted_apply(<<"~bundler@1.0/topup">>, <<"operator">>,
                        Signed, fun() -> send_topup(Signed, Opts) end, Opts);
                {error, _} ->
                    refuse(400, <<"no-created">>,
                        <<"A top-up must sign `created', a time later than the last one's.">>)
            end
    end.

send_topup(Signed, Opts) ->
    NodeOpts = hb_http_server:with_node_committer(Opts),
    From = hb_util:human_id(ar_wallet:to_address(
        hb_opts:get(priv_wallet, no_viable_wallet, NodeOpts))),
    For = hb_maps:get(<<"for">>, Signed, From, Opts),
    maybe
        {ok, Amount} ?= positive_int(hb_maps:get(<<"amount">>, Signed, none, Opts)),
        true ?= hb_maps:get(<<"from">>, Signed, none, Opts) =:= From orelse
            refuse(409, <<"wrong-wallet">>,
                <<"`from' must be this node's wallet, ", From/binary, ".">>),
        true ?= hb_util:is_human_id(For) orelse
            refuse(400, <<"invalid-address">>, <<"`for' is an Arweave address.">>),
        {ok, Bundler} ?= topup_bundler(Signed, Opts),
        {ok, Terms} ?= bundler_terms(Bundler, Opts),
        #{ <<"wallet">> := To, <<"fee-percent">> := Fee } = Terms,
        true ?= hb_maps:get(<<"wallet">>, Signed, To, Opts) =:= To orelse
            refuse(409, <<"wrong-bundler-wallet">>,
                <<"The bundler names the wallet ", To/binary, ", not the one signed.">>),
        true ?= To =/= From orelse
            refuse(409, <<"same-wallet">>,
                <<"The bundler's wallet is this node's: fund it from another wallet.">>),
        {ok, TXID, Reward} ?= transfer(To, Amount, [{?CREDIT_TAG, For}], NodeOpts),
        ?event(bundler_short, {bundler_topup, {id, TXID}, {to, To}, {for, For},
            {amount, Amount}}),
        {ok, #{
            % Not `id': that is the reply message's own.
            <<"transfer">> => TXID,
            <<"bundler">> => Bundler,
            <<"from">> => From,
            <<"wallet">> => To,
            <<"for">> => For,
            <<"amount">> => Amount,
            <<"reward">> => Reward,
            <<"fee-percent">> => Fee,
            <<"credits">> => net(Amount, Fee),
            <<"confirmations">> => maps:get(<<"confirmations">>, Terms, 3)
        }}
    end.

%% A term as text for a reply, at most 1 KiB.
why(Term) when is_binary(Term) -> binary:part(Term, 0, min(1024, byte_size(Term)));
why(Term) -> why(iolist_to_binary(io_lib:format("~0tp", [Term]))).

refuse(Status, Error, Details) ->
    {error, #{ <<"status">> => Status, <<"error">> => Error, <<"details">> => Details }}.

positive_int(Value) ->
    case hb_util:safe_int(Value) of
        {ok, N} when N > 0 -> {ok, N};
        _ -> refuse(400, <<"invalid-amount">>, <<"`amount' is a whole number of winston.">>)
    end.

%% The bundler a top-up pays: the signed `bundler', else the first in
%% `bundler-ans104'. Either is a node's URL, with or without its
%% `/~bundler@1.0/...' path.
topup_bundler(Signed, Opts) ->
    case hb_maps:get(<<"bundler">>, Signed, not_found, Opts) of
        not_found ->
            case hb_opts:get(bundler_ans104, not_found, Opts) of
                URL when is_binary(URL) -> {ok, bundler_base(URL)};
                [URL | _] when is_binary(URL) -> {ok, bundler_base(URL)};
                _ -> refuse(400, <<"no-bundler">>,
                    <<"Name the `bundler': `bundler-ans104' names none.">>)
            end;
        URL -> {ok, bundler_base(URL)}
    end.

%% A node's base URL, from its URL with or without a `/~bundler@1.0' path.
bundler_base(URL) ->
    case binary:split(hb_util:bin(URL), <<"/", ?SELF_BUNDLER/binary>>) of
        [Base, _] when Base =/= <<>> -> Base;
        _ -> hb_util:bin(string:trim(hb_util:list(URL), trailing, "/"))
    end.

%% The terms of a bundler, read from its `balance'.
bundler_terms(Base, Opts) ->
    URL = hb_util:list(<<Base/binary, "/", ?SELF_BUNDLER/binary, "/balance">>),
    case httpc:request(get, {URL, [{"accept", "application/json"}]},
            [{timeout, 15000}], [{body_format, binary}]) of
        {ok, {{_, 200, _}, _, Body}} ->
            try hb_json:decode(Body) of
                Terms = #{ <<"wallet">> := W, <<"fee-percent">> := F } ->
                    case {hb_util:is_human_id(W), hb_util:safe_int(F)} of
                        {true, {ok, Fee}} when Fee >= 0, Fee < 100 ->
                            {ok, Terms#{ <<"fee-percent">> => Fee }};
                        _ -> unreadable_terms(URL, <<"no valid wallet and fee">>)
                    end;
                _ -> unreadable_terms(URL, <<"no wallet and fee">>)
            catch _:_ -> unreadable_terms(URL, <<"not JSON">>)
            end;
        {ok, {{_, Status, _}, _, _}} ->
            unreadable_terms(URL, <<"status ", (integer_to_binary(Status))/binary>>);
        Error -> unreadable_terms(URL, why(Error))
    end.

unreadable_terms(URL, Why) ->
    refuse(502, <<"bundler-terms-unreadable">>,
        <<"Could not read the bundler's terms at ", (hb_util:bin(URL))/binary,
            ": ", Why/binary, ". Nothing was sent.">>).

%% @doc Send `Amount' winston to `To' from the wallet in `Opts', with
%% `Tags', as an Arweave L1 transfer: `{ok, TXID, Reward}'. The reward is
%% the network's price for a transfer to `To', which pays the new-wallet fee
%% when `To' has never held AR.
transfer(To, Amount, Tags, Opts) ->
    Arweave = #{ <<"device">> => <<"arweave@2.9">> },
    maybe
        {ok, Reward} ?= hb_ao:resolve(Arweave,
            #{ <<"path">> => <<"/price">>, <<"size">> => 0, <<"target">> => To }, Opts),
        {ok, Anchor} ?= hb_ao:resolve(Arweave, #{ <<"path">> => <<"/tx_anchor">> }, Opts),
        Wallet = hb_opts:get(priv_wallet, no_viable_wallet, Opts),
        TX = ar_tx:normalize(ar_tx:sign(#tx{
            format = 2,
            target = hb_util:native_id(To),
            quantity = Amount,
            reward = hb_util:int(Reward),
            anchor = Anchor,
            tags = Tags,
            data = <<>>,
            data_size = 0
        }, Wallet)),
        % Posted as the signed header itself, to the gateway deposits are
        % read from, so the ID replied is the one mined.
        Gateway = credit_gateway(Opts),
        Body = hb_json:encode(ar_tx:tx_to_json_struct(TX)),
        {ok, {{_, Status, _}, _, Reply}} ?= httpc:request(post,
            {Gateway ++ "/tx", [], "application/json", Body},
            [{timeout, 30000}], [{body_format, binary}]),
        true ?= (Status >= 200 andalso Status < 300) orelse
            {error, {gateway_refused, Status, why(Reply)}},
        {ok, hb_util:human_id(TX#tx.id), hb_util:int(Reward)}
    else
        {error, Reason} -> refuse(502, <<"transfer-failed">>, why(Reason));
        Other -> refuse(502, <<"transfer-failed">>, why(Other))
    end.


%%% Turbo-compatible keys. Turbo's SDK and the tools built on it call
%%% `/v1/...' paths, which a node's proxy maps onto these keys
%%% (docs/bundler-operators.md): `turbo-tx' for `POST /v1/tx/<token>' (the
%%% item as `application/ans104'), `turbo-account' for
%%% `/v1/account/balance/arweave' (GET a balance, POST a deposit's `tx_id'),
%%% `turbo-price' for `/v1/price/bytes/<n>' and `/v1/price/arweave/<winston>',
%%% and `turbo-info' for `/v1/info'. A reply is a JSON body, as Turbo's are:
%%% its keys are camelCase, which a message's keys would not keep. Here a
%%% winc is a winston of balance: Turbo's credits are its own unit.

-define(TURBO_VERSION, <<"0.2.0">>).

json(Map) -> json(200, Map).
json(Status, Map) ->
    {ok, #{ <<"status">> => Status, <<"content-type">> => <<"application/json">>,
        <<"body">> => hb_json:encode(Map) }}.

%% @doc Take an item as `item' does, and answer with Turbo's receipt. An item
%% the bundler already holds is answered with a receipt charging nothing.
turbo_tx(Base, Req, Opts) ->
    case item(Base, Req, Opts) of
        {ok, #{ <<"id">> := ID } = Taken} ->
            json(#{
                <<"id">> => ID,
                <<"owner">> => signer(Req, Opts),
                <<"winc">> => integer_to_binary(maps:get(<<"price">>, Taken, 0)),
                <<"timestamp">> => maps:get(<<"timestamp">>, Taken),
                <<"version">> => ?TURBO_VERSION,
                <<"dataCaches">> => [],
                <<"fastFinalityIndexes">> => []
            });
        Error -> Error
    end.

%% @doc GET: an address's balance in Turbo's shape (`address'). POST: credit
%% a deposit now, by its `tx_id', rather than at the next poll: 202 while it
%% is not mined deep enough, then 200, once, however often it is posted. A
%% deposit credits who it always does (`deposits/1'), whoever posts it.
turbo_account(_Base, Req, Opts) ->
    ensure_server(Opts),
    case hb_maps:get(<<"method">>, Req, <<"GET">>, Opts) of
        <<"POST">> -> turbo_fund(fund_tx_id(Req, Opts), Opts);
        _ ->
            case hb_maps:get(<<"address">>, Req, not_found, Opts) of
                Address when is_binary(Address), byte_size(Address) == 43 ->
                    W = integer_to_binary(dev_bundler_cache:balance(Address, Opts)),
                    json(#{ <<"winc">> => W, <<"controlledWinc">> => W,
                        <<"effectiveBalance">> => W, <<"givenApprovals">> => [],
                        <<"receivedApprovals">> => [] });
                _ -> refuse(400, <<"invalid-address">>, <<"`address' is an Arweave address.">>)
            end
    end.

fund_tx_id(Req, Opts) ->
    case hb_maps:get(<<"tx_id">>, Req, not_found, Opts) of
        not_found ->
            try hb_json:decode(hb_maps:get(<<"body">>, Req, <<>>, Opts)) of
                #{ <<"tx_id">> := ID } -> ID;
                _ -> none
            catch _:_ -> none
            end;
        ID -> ID
    end.

turbo_fund(TXID, Opts) ->
    case is_binary(TXID) andalso hb_util:is_human_id(TXID) of
        false -> refuse(400, <<"invalid-tx-id">>, <<"Transaction ID is invalid!">>);
        true ->
            Gateway = credit_gateway(Opts),
            try
                Height = gateway_height(Gateway, Opts),
                Edges = transfers(Gateway, wallet_address(Opts), [TXID], null, Opts),
                Found = lists:usort([ D || D = {ID, _, _, _} <- deposits(Edges), ID =:= TXID ]),
                Deep = [ D || D = {_, _, _, BH} <- Found, is_integer(BH),
                    Height - BH + 1 >= credit_confirmations(Opts) ],
                case {Deep, Found} of
                    {[], []} ->
                        refuse(404, <<"not-found">>, <<"Transaction ID not found!">>);
                    {[], [D | _]} ->
                        json(202, #{ <<"message">> => <<"Transaction pending">>,
                            <<"pendingTransaction">> => fund_record(D, Opts) });
                    {[D = {ID, Address, W, _} | _], _} ->
                        case credit(ID, Address, net(W, fee_percent(Opts)), Opts) of
                            R when R =:= ok; R =:= already ->
                                json(#{ <<"message">> => <<"Transaction credited">>,
                                    <<"creditedTransaction">> => fund_record(D, Opts) });
                            Error -> refuse(503, <<"credit-failed">>, why(Error))
                        end
                end
            catch Class:Reason ->
                refuse(503, <<"gateway-unreadable">>, why({Class, Reason}))
            end
    end.

fund_record({ID, Address, W, BH}, Opts) ->
    Record = #{
        <<"transactionId">> => ID,
        <<"transactionQuantity">> => integer_to_binary(W),
        <<"tokenType">> => <<"arweave">>,
        <<"destinationAddress">> => Address,
        <<"destinationAddressType">> => <<"arweave">>,
        <<"winstonCreditAmount">> => integer_to_binary(net(W, fee_percent(Opts)))
    },
    case BH of
        pending -> Record;
        _ -> Record#{ <<"blockHeight">> => BH }
    end.

%% @doc The price of `bytes' bytes, or what a deposit of `winston' credits
%% after the fee, in Turbo's shape.
turbo_price(_Base, Req, Opts) ->
    case {hb_util:safe_int(hb_maps:get(<<"bytes">>, Req, none, Opts)),
          hb_util:safe_int(hb_maps:get(<<"winston">>, Req, none, Opts))} of
        {{ok, Bytes}, _} when Bytes >= 0 ->
            case anyone(Opts) orelse chunk_price(Opts) of
                true -> json(#{ <<"winc">> => <<"0">>, <<"adjustments">> => [] });
                {ok, ChunkPrice} ->
                    json(#{ <<"winc">> => integer_to_binary(price(Bytes, ChunkPrice)),
                        <<"adjustments">> => [] });
                {error, Reason} -> refuse(503, <<"price-unavailable">>, why(Reason))
            end;
        {_, {ok, W}} when W >= 0 ->
            json(#{ <<"winc">> => integer_to_binary(net(W, fee_percent(Opts))),
                <<"fees">> => [], <<"actualPaymentAmount">> => integer_to_binary(W) });
        _ -> refuse(400, <<"invalid-amount">>, <<"Give `bytes' or `winston'.">>)
    end.

%% @doc Where deposits go, in Turbo's shape: its SDK sends a top-up to
%% `addresses.arweave' and posts the transfer to `gateway'.
turbo_info(_Base, _Req, Opts) ->
    json(#{
        <<"version">> => ?TURBO_VERSION,
        <<"addresses">> => #{ <<"arweave">> => wallet_address(Opts) },
        <<"gateway">> => hb_util:bin(credit_gateway(Opts)),
        <<"freeUploadLimitBytes">> => 0
    }).

%% @doc Cache a verified item and queue it for its bundle. The reply names the
%% winston its signer was charged (`price').
queue_verified(Item, ItemID, Payer, BundledSize, Price, Req, Opts) ->
    ServerPID = ensure_server(Opts),
    case cache_item(Item, Opts) of
        ok ->
            {ok, Metering} = hb_device_load:reference(<<"metering@1.0">>, Opts),
            Metering:consume(<<"arweave-bytes">>, BundledSize, Opts),
            Response = #{
                <<"id">> => ItemID,
                <<"timestamp">> => erlang:system_time(millisecond),
                <<"price">> => Price
            },
            enqueue_item(ServerPID, Item, BundledSize, Response, Req, Opts);
        {error, Reason} ->
            ?event(
                bundler_short,
                {cache_write_failed, {id, {explicit, ItemID}}, {reason, Reason}}
            ),
            % Not taken, so not paid for: a re-post is charged afresh.
            Price > 0 andalso ledger(Opts, {refund, Payer, ItemID, BundledSize, Price}),
            {error, Reason}
    end.

%% @doc Verify the subject by extracting committed fields and checking signatures.
%% The item is the subject with its signed ANS-104 commitments alone: an item
%% in a bundle carries its ANS-104 signature and no other, so a subject with
%% no such commitment is unsigned, and the item's ID is its ANS-104 ID.
%% Returns {ok, Item} or {error, Reason}.
verify_message(Req, Opts) ->
    ANS104 =
        hb_message:with_commitments(
            #{
                <<"commitment-device">> => <<"ans104@1.0">>,
                <<"committer">> => '_'
            },
            Req,
            Opts
        ),
    case hb_message:with_only_committed(ANS104, Opts) of
        {ok, Item} ->
            case hb_message:signers(Item, Opts) of
                [] ->
                    ?event(
                        bundler_short,
                        {verify_failed, {reason, unsigned_item}}
                    ),
                    {error, unsigned_item};
                _ ->
                    case hb_message:verify(Item, all, Opts) of
                        true -> {ok, Item};
                        false ->
                            ?event(
                                bundler_short,
                                {verify_failed,
                                    {id,
                                        {string, hb_message:id(Item, signed, Opts)}
                                    },
                                    {reason, signature_verification_failed}
                                },
                                Opts
                            ),
                            {error, signature_verification_failed}
                    end
            end;
        {error, Reason} ->
            ?event(bundler_short, {verify_failed, {reason, Reason}}),
            {error, Reason}
    end.

%% @doc Format an error signifier for external responses.
error_to_bin({error, Reason}) -> error_to_bin(Reason);
error_to_bin(Reason) ->
    binary:replace(hb_util:bin(Reason), <<"_">>, <<"-">>, [global]).

%% @doc Cache an item. Returns ok, or {error, Msg} with a 500 status and the
%% type and details of the failure: an exception of the write, or the badmatch
%% of a write that returns anything but ok.
cache_item(Item, Opts) ->
    try
        ok = dev_bundler_cache:write_item(Item, Opts),
        % Commit the item to disk before the upload is answered.
        ok = hb_store:flush(hb_opts:get(store, no_viable_store, Opts), Opts)
    catch
        Type:ExceptionReason ->
            {error, #{
                <<"status">> => 500,
                <<"error">> => <<"cache-write-failed">>,
                <<"type">> => hb_util:bin(Type),
                <<"details">> =>
                    hb_util:bin(hb_format:term(ExceptionReason, Opts))
            }}
    end.

%% @doc Queue an item, optionally blocking until its bundle is complete.
enqueue_item(ServerPID, Item, BundledSize, Response, Req, Opts) ->
    case hb_util:bool(hb_maps:get(<<"await">>, Req, false, Opts)) of
        true ->
            Ref = make_ref(),
            MonitorRef = erlang:monitor(process, ServerPID),
            ServerPID ! {enqueue_item, Item, BundledSize, {self(), Ref}},
            receive
                {bundle_complete, Ref, Completion} ->
                    erlang:demonitor(MonitorRef, [flush]),
                    {ok, maps:merge(Response, Completion)};
                {'DOWN', MonitorRef, process, ServerPID, Reason} ->
                    {error, #{
                        <<"status">> => 500,
                        <<"error">> => <<"bundle-dispatch-failed">>,
                        <<"details">> => error_to_bin(Reason)
                    }}
            end;
        false ->
            % Queue the item for bundling (fire-and-forget, ignore errors).
            ServerPID ! {enqueue_item, Item, BundledSize, undefined},
            {ok, Response}
    end.

%%% Bundling server.

%% @doc Look up the registration name for this node's bundler server.
%% The key is the HTTP server's cryptographic address, so each HTTP server
%% gets its own bundler process.
server_name(Opts) ->
    {bundler_server, server_address(Opts)}.

%% @doc Find the cryptographic address of the HTTP server that owns this
%% bundler. Direct tests without an HTTP server use their configured wallet.
server_address(Opts) ->
    case hb_opts:get(<<"http-server">>, undefined, Opts) of
        undefined ->
            Wallet = hb_opts:get(priv_wallet, hb:wallet(), Opts),
            hb_util:human_id(ar_wallet:to_address(Wallet));
        Address ->
            hb_util:bin(Address)
    end.

%% @doc Return the PID of the bundler server. If the server is not running,
%% it is started and registered with the name returned by `server_name/1'.
%% The items it recovers are listed before it starts, so an item that a
%% request caches once it has started is queued by that request alone.
ensure_server(Opts) ->
    Name = server_name(Opts),
    case hb_name:lookup(Name) of
        PID when is_pid(PID) -> PID;
        undefined ->
            ItemIDs = dev_bundler_cache:list_item_ids(Opts),
            ServerOpts = server_opts(Opts),
            hb_name:singleton(Name, fun() -> init(ItemIDs, ServerOpts) end)
    end.

%% @doc The options bundles are signed and paid under: the wallet in
%% `bundler-key-location', else the configured identity, else the node's key.
server_opts(Opts) ->
    case hb_opts:get(bundler_key_location, not_found, Opts) of
        not_found ->
            {ok, ServerOpts} =
                case hb_opts:get(bundler_identity, not_found, Opts) of
                    not_found -> {ok, hb_http_server:with_node_committer(Opts)};
                    Identity -> hb_opts:as(Identity, Opts)
                end,
            ServerOpts;
        Path ->
            Opts#{ <<"priv-wallet">> => ar_wallet:load_keyfile(hb_util:list(Path)) }
    end.

%% @doc Return the current bundler server state for tests.
get_state() ->
    get_state(#{}).
get_state(Opts) ->
    Name = server_name(Opts),
    case hb_name:lookup(Name) of
        undefined -> undefined;
        PID ->
            PID ! {get_state, self(), Ref = make_ref()},
            receive
                {state, Ref, State} -> State
            after 1000 -> timeout
            end
    end.

%% @doc Initialize the bundler server.
init(ItemIDs, Opts) ->
    NumWorkers = hb_opts:get(bundler_workers, ?DEFAULT_NUM_WORKERS, Opts),
    Workers = lists:map(
        fun(_) ->
            WorkerPID = spawn_link(fun dev_bundler_task:worker_loop/0),
            {WorkerPID, idle}
        end,
        lists:seq(1, NumWorkers)
    ),
    InitialState = #state{
        max_size = hb_opts:get(bundler_max_size, ?DEFAULT_MAX_SIZE, Opts),
        max_idle_time = hb_opts:get(
            bundler_max_idle_time, ?DEFAULT_MAX_IDLE_TIME, Opts),
        max_items = hb_opts:get(bundler_max_items, ?DEFAULT_MAX_ITEMS, Opts),
        queue = [],
        bytes = 0,
        workers = maps:from_list(Workers),
        task_queue = queue:new(),
        bundles = #{},
        opts = Opts
    },
    dev_bundler_recovery:recover_unbundled_items(self(), ItemIDs, Opts),
    dev_bundler_recovery:recover_bundles(self(), Opts),
    start_credits(Opts),
    server(assign_tasks(InitialState), Opts).

%% @doc Credit balances from Arweave transfers to the bundler wallet tagged
%% `Bundler-Credit', every `bundler-credit-poll-ms' (default 5 minutes),
%% beside the server and linked to it. Each transfer credits once.
start_credits(Opts) ->
    Every = hb_util:int(hb_opts:get(bundler_credit_poll_ms, 300000, Opts)),
    spawn_link(fun() -> credit_loop(Every, Opts) end),
    ok.

credit_loop(Every, Opts) ->
    try credit_transfers(Opts)
    catch Class:Reason -> ?event(warning, {bundler_credits_unread, Class, Reason})
    end,
    timer:sleep(Every),
    credit_loop(Every, Opts).

credit_transfers(Opts) ->
    Gateway = credit_gateway(Opts),
    Depth = credit_confirmations(Opts),
    Height = gateway_height(Gateway, Opts),
    Fee = fee_percent(Opts),
    Credits = credits(transfers(Gateway, wallet_address(Opts), null, Opts), Height, Depth),
    Done = [ R || {ID, Signer, W} <- Credits, R <- [credit(ID, Signer, net(W, Fee), Opts)], R =:= ok ],
    Done =/= [] andalso ?event(bundler_short, {bundler_credited, length(Done)}),
    ok.

credit_gateway(Opts) ->
    hb_util:list(hb_opts:get(bundler_credit_gateway, <<"https://arweave.net">>, Opts)).

gateway_height(Gateway, Opts) ->
    {ok, {{_, 200, _}, _, H}} = httpc:request(get,
        {Gateway ++ "/height", []}, [{timeout, 15000}], [{body_format, binary}]),
    binary_to_integer(string:trim(H)).

%% How deep a transfer is mined before it credits (default 3).
credit_confirmations(Opts) ->
    hb_util:int(hb_opts:get(bundler_credit_confirmations, 3, Opts)).

%% @doc The share of a deposit the operator keeps, in whole percent: 0 up to
%% 99. Any other value raises, so no transfer is credited until it is fixed.
fee_percent(Opts) ->
    case hb_util:int(hb_opts:get(bundler_fee_percent, 0, Opts)) of
        Fee when Fee >= 0, Fee < 100 -> Fee
    end.

%% @doc What a deposit of `Winston' credits after a fee of `Fee' percent,
%% rounded down.
net(Winston, Fee) -> Winston * (100 - Fee) div 100.

%% Every transfer to the wallet (or the ones of `$i'): a gateway filters tags
%% only by name and value, so the tag is matched here (`credits/3').
-define(CREDITS_QUERY, <<"query($r:[String!],$i:[ID!],$a:String){transactions(recipients:$r,"
    "ids:$i,first:100,after:$a){pageInfo{hasNextPage} "
    "edges{cursor node{id owner{address} quantity{winston} tags{name value} "
    "block{height} bundledIn{id}}}}}">>).

transfers(Gateway, Wallet, After, Opts) -> transfers(Gateway, Wallet, null, After, Opts).
transfers(Gateway, Wallet, IDs, After, Opts) ->
    Body = hb_json:encode(#{ <<"query">> => ?CREDITS_QUERY,
        <<"variables">> => #{ <<"r">> => [Wallet], <<"i">> => IDs, <<"a">> => After } }),
    {ok, {{_, 200, _}, _, Response}} = httpc:request(post,
        {Gateway ++ "/graphql", [], "application/json", Body},
        [{timeout, 15000}], [{body_format, binary}]),
    #{ <<"data">> := #{ <<"transactions">> := #{ <<"edges">> := Edges,
        <<"pageInfo">> := #{ <<"hasNextPage">> := More } } } } = hb_json:decode(Response),
    case {More, Edges} of
        {true, [_ | _]} ->
            Edges ++ transfers(Gateway, Wallet, IDs,
                maps:get(<<"cursor">>, lists:last(Edges)), Opts);
        _ -> Edges
    end.

%% @doc The credits in a list of GraphQL edges, as `{TXID, Address, Winston}':
%% L1 transfers only (a bundled item moves no AR), of a positive quantity,
%% mined at least `Depth' deep (`deposits/1').
credits(Edges, Height, Depth) ->
    lists:usort([ {ID, Address, W}
    || {ID, Address, W, BH} <- deposits(Edges),
       is_integer(BH), Height - BH + 1 >= Depth ]).

%% @doc Every deposit in a list of GraphQL edges, mined or not, as `{TXID,
%% Address, Winston, BlockHeight | pending}': an L1 transfer of a positive
%% quantity. Every deposit credits someone: the address its credit tag names
%% (`Bundler-Credit', or Turbo's `Turbo-Credit-Destination-Address'), if it
%% names exactly one valid address, else its sender, who paid it. A transfer
%% is never left to the operator for want of a tag.
deposits(Edges) ->
    [ {ID, Address, W, case Node of
            #{ <<"block">> := #{ <<"height">> := BH } } when is_integer(BH) -> BH;
            _ -> pending
        end}
    || #{ <<"node">> := Node } <- Edges,
       #{ <<"id">> := ID, <<"quantity">> := #{ <<"winston">> := WBin } } <- [Node],
       maps:get(<<"bundledIn">>, Node, null) =:= null,
       {ok, W} <- [hb_util:safe_int(WBin)], W > 0,
       Address <- [deposit_address(Node)],
       Address =/= none ].

deposit_address(Node) ->
    Named = [ V || #{ <<"name">> := N, <<"value">> := V } <- maps:get(<<"tags">>, Node, []),
        lists:member(N, [?CREDIT_TAG, ?TURBO_CREDIT_TAG]) ],
    Sender = case Node of
        #{ <<"owner">> := #{ <<"address">> := A } } -> A;
        _ -> none
    end,
    case Named of
        [Address] ->
            case hb_util:is_human_id(Address) of
                true -> Address;
                false -> valid_or_none(Sender)
            end;
        _ -> valid_or_none(Sender)
    end.

valid_or_none(Address) ->
    case is_binary(Address) andalso hb_util:is_human_id(Address) of
        true -> Address;
        false -> none
    end.


%% @doc The main loop of the bundler server.
server(State = #state{max_idle_time = MaxIdleTime}, Opts) ->
    receive
        {enqueue_item, Item} ->
            State1 =
                add_to_queue(
                    Item,
                    bundled_item_size(Item, Opts),
                    undefined,
                    State,
                    Opts
                ),
            server(assign_tasks(maybe_dispatch(State1)), Opts);
        {enqueue_item, Item, BundledSize, Waiter} ->
            State1 = add_to_queue(Item, BundledSize, Waiter, State, Opts),
            server(assign_tasks(maybe_dispatch(State1)), Opts);
        {dispatch_queue, Timestamp} ->
            ?event(bundler_short, {dispatched_queue_start, calendar:now_to_universal_time(Timestamp)}),
            server(assign_tasks(dispatch_queue(State)), Opts);
        {recover_bundle, CommittedTX, Items} ->
            State1 = recover_bundle(CommittedTX, Items, State),
            server(assign_tasks(State1), Opts);
        {task_complete, WorkerPID, Task, Result} ->
            State1 = handle_task_complete(WorkerPID, Task, Result, State),
            server(assign_tasks(State1), Opts);
        {task_failed, WorkerPID, Task, Reason} ->
            State1 = handle_task_failed(WorkerPID, Task, Reason, State),
            server(assign_tasks(State1), Opts);
        {retry_task, Task} ->
            State1 = enqueue_task(Task, State),
            server(assign_tasks(State1), Opts);
        {get_state, From, Ref} ->
            From ! {state, Ref, State},
            server(State, Opts);
        stop ->
            maps:foreach(
                fun(WorkerPID, _) -> WorkerPID ! stop end,
                State#state.workers
            ),
            exit(normal)
    after MaxIdleTime ->
        server(assign_tasks(dispatch_queue(State)), Opts)
    end.

%% @doc Add an item to the queue. Update the state with the queue's total
%% bundled byte size.
%% Note: Item has already been verified and cached before reaching here.
add_to_queue(Item, BundledSize, Waiter, State0, Opts) ->
    State = #state{ queue = Queue, bytes = Bytes, dispatch_ref = DispatchRef } =
        make_room(BundledSize, State0),
    NewQueue = [{Item, BundledSize, Waiter} | Queue],
    NewBytes = Bytes + BundledSize,
    ?event(bundler_short, {queueing_item, 
        {id, {explicit, hb_message:id(Item, signed, Opts)}},
        {size, BundledSize},
        {queue_size, length(NewQueue)},
        {queue_bytes, NewBytes}
    }),
    UpdatedDispatchRef = if Queue =:= [] ->
        MaxBundleDispatchTimeout =
            hb_opts:get(
                bundler_max_bundle_dispatch_delay,
                ?DEFAULT_BUNDLER_MAX_DISPATCH_TIMEOUT,
                Opts
            ),
        ?event(bundler_short, {scheduling_max_bundle_dispatch_timeout, {dispatch_timeout, MaxBundleDispatchTimeout}}, Opts),
        erlang:send_after(
            MaxBundleDispatchTimeout,
            self(),
            {dispatch_queue, erlang:timestamp()}
        );
    true -> DispatchRef
    end,
    State#state{queue = NewQueue, bytes = NewBytes, dispatch_ref = UpdatedDispatchRef}.

%% @doc Dispatch the queue if it is ready.
%% Only dispatches up to max_items at a time to respect the limit.
maybe_dispatch(State = #state{queue = Q, max_items = MaxItems}) ->
    case dispatchable(State) of
        true ->
            {ToDispatch, Remaining} = split_queue(Q, MaxItems),
            State1 = create_bundle(ToDispatch, State),
            NewState = State1#state{
                queue = Remaining,
                bytes = queue_bytes(Remaining)
            },
            maybe_dispatch(NewState);
        false -> State
    end.

%% @doc Split a queue into items to dispatch (up to max) and remaining items.
split_queue(Queue, MaxItems) when length(Queue) =< MaxItems ->
    {Queue, []};
split_queue(Queue, MaxItems) ->
    {ToDispatch, Remaining} = lists:split(MaxItems, Queue),
    {ToDispatch, Remaining}.

%% @doc Returns whether the queue is dispatchable.
dispatchable(#state{queue = Q, max_items = MaxLen}) when length(Q) >= MaxLen ->
    true;
dispatchable(#state{queue = Q, bytes = Bytes, max_size = MaxSize}) ->
    bundle_bytes(Bytes, length(Q)) >= MaxSize.

%% Dispatch the queue first if an item of `Size' would take its bundle past
%% `max_size': the bundle is priced by the chunks its data spans, so the item
%% that would overflow it starts the next one. A lone item is never held back.
make_room(_Size, State = #state{ queue = [] }) -> State;
make_room(Size, State = #state{ queue = Q, bytes = Bytes, max_size = MaxSize }) ->
    case bundle_bytes(Bytes + Size, length(Q) + 1) > MaxSize of
        true -> dispatch_queue(State);
        false -> State
    end.

%% The data size of a bundle of `Count' items whose bundled sizes add to
%% `Bytes': the ANS-104 header is a 32-byte count and 64 bytes per item.
bundle_bytes(Bytes, Count) -> 32 + 64 * Count + Bytes.

%% @doc Return the total size of a queue of items.
queue_bytes(Items) ->
    lists:sum([BundledSize || {_Item, BundledSize, _Waiter} <- Items]).

%% @doc Dispatch all currently queued items immediately.
dispatch_queue(State = #state{queue = []}) ->
    State;
dispatch_queue(State = #state{queue = Queue, dispatch_ref = DispatchRef}) ->
    case is_reference(DispatchRef) of 
        true -> erlang:cancel_timer(DispatchRef);
        false -> no_op
    end,
    create_bundle(Queue, State#state{queue = [], bytes = 0, dispatch_ref = undefined}).

%% @doc Create a bundle and enqueue its initial post task.
create_bundle([], State) ->
    State;
create_bundle(QueuedItems, State = #state{bundles = Bundles, opts = Opts}) ->
    {Items, ItemSizes, Waiters} = lists:unzip3(QueuedItems),
    BundleID = make_ref(),
    Bundle = #bundle{
        id = BundleID,
        items = Items,
        item_sizes = ItemSizes,
        status = initializing,
        tx = undefined,
        proofs = #{},
        waiters = Waiters,
        start_time = erlang:timestamp()
    },
    State1 = State#state{
        bundles = maps:put(BundleID, Bundle, Bundles)
    },
    ?event(
        bundler_short,
        {dispatching_bundle,
            {timestamp, dev_bundler_task:format_timestamp()},
            {bundle_id, BundleID},
            {num_items, length(Items)}
        }
    ),
    Task = #task{
        bundle_id = BundleID,
        type = post_tx,
        data = Items,
        opts = Opts
    },
    enqueue_task(Task, State1).

%% @doc Enqueue a task for worker execution.
enqueue_task(Task, State = #state{task_queue = Queue}) ->
    State#state{task_queue = queue:in(Task, Queue)}.

%% @doc Assign pending tasks to all idle workers.
assign_tasks(State = #state{workers = Workers}) ->
    IdleWorkers = maps:filter(
        fun(_, Status) -> Status =:= idle end,
        Workers
    ),
    assign_tasks(maps:keys(IdleWorkers), State).

assign_tasks([], State) ->
    State;
assign_tasks([WorkerPID | Rest], State = #state{workers = Workers, task_queue = Queue}) ->
    case queue:out(Queue) of
        {{value, Task}, Queue1} ->
            WorkerPID ! {execute_task, self(), Task},
            State1 = State#state{
                task_queue = Queue1,
                workers = maps:put(WorkerPID, {busy, Task}, Workers)
            },
            assign_tasks(Rest, State1);
        {empty, _} ->
            State
    end.

%% @doc Handle successful task completion.
handle_task_complete(WorkerPID, Task, Result, State = #state{
        workers = Workers,
        bundles = Bundles
    }) ->
    #task{bundle_id = BundleID} = Task,
    ?event(debug_bundler, dev_bundler_task:log_task(task_complete, Task, [])),
    State1 = State#state{
        workers = maps:put(WorkerPID, idle, Workers)
    },
    case maps:get(BundleID, Bundles, undefined) of
        undefined ->
            ?event(bundler_short, {bundle_not_found, BundleID}),
            State1;
        Bundle ->
            task_completed(Task, Bundle, Result, State1)
    end.

%% @doc Handle task failure and schedule a retry.
handle_task_failed(WorkerPID, Task, Reason, State = #state{
        workers = Workers,
        opts = Opts
    }) ->
    RetryCount = Task#task.retry_count,
    BaseDelay = hb_opts:get(
        retry_base_delay_ms, ?DEFAULT_RETRY_BASE_DELAY_MS, Opts),
    MaxDelay = hb_opts:get(
        retry_max_delay_ms, ?DEFAULT_RETRY_MAX_DELAY_MS, Opts),
    Jitter = hb_opts:get(retry_jitter, ?DEFAULT_RETRY_JITTER, Opts),
    BaseDelayWithBackoff = min(BaseDelay * (1 bsl RetryCount), MaxDelay),
    JitterFactor = (rand:uniform() * 2 - 1) * Jitter,
    Delay = round(BaseDelayWithBackoff * (1 + JitterFactor)),
    ?event(
        bundler_short,
        dev_bundler_task:log_task(task_failed_retrying, Task, [
            {reason, {explicit, Reason}},
            {retry_count, RetryCount},
            {delay_ms, Delay}
        ])
    ),
    Task1 = Task#task{retry_count = RetryCount + 1},
    erlang:send_after(Delay, self(), {retry_task, Task1}),
    State#state{
        workers = maps:put(WorkerPID, idle, Workers)
    }.

%% @doc Apply task completion effects to server state.
task_completed(#task{bundle_id = BundleID, type = post_tx}, Bundle, CommittedTX, State) ->
    Bundles = State#state.bundles,
    Opts = State#state.opts,
    Bundle1 = Bundle#bundle{status = tx_posted, tx = CommittedTX},
    State1 = State#state{
        bundles = maps:put(BundleID, Bundle1, Bundles)
    },
    BuildProofsTask = #task{
        bundle_id = BundleID,
        type = build_proofs,
        data = CommittedTX,
        opts = Opts
    },
    enqueue_task(BuildProofsTask, State1);
task_completed(#task{bundle_id = BundleID, type = build_proofs}, Bundle, Proofs, State) ->
    Bundles = State#state.bundles,
    Opts = State#state.opts,
    case Proofs of
        [] ->
            bundle_complete(Bundle, State);
        _ ->
            ProofsMap = maps:from_list([
                {maps:get(offset, Proof), #proof{proof = Proof, status = pending}}
                || Proof <- Proofs
            ]),
            Bundle1 = Bundle#bundle{
                proofs = ProofsMap,
                status = proofs_built
            },
            State1 = State#state{
                bundles = maps:put(BundleID, Bundle1, Bundles)
            },
            lists:foldl(
                fun(ProofData, StateAcc) ->
                    ProofTask = #task{
                        bundle_id = BundleID,
                        type = post_proof,
                        data = ProofData,
                        opts = Opts
                    },
                    enqueue_task(ProofTask, StateAcc)
                end,
                State1,
                Proofs
            )
    end;
task_completed(
        #task{bundle_id = BundleID, type = post_proof, data = ProofData},
        Bundle,
        _Result,
        State
    ) ->
    Bundles = State#state.bundles,
    Offset = maps:get(offset, ProofData),
    Proofs = Bundle#bundle.proofs,
    Proofs1 = maps:update_with(
        Offset,
        fun(Proof) -> Proof#proof{status = seeded} end,
        Proofs
    ),
    Bundle1 = Bundle#bundle{proofs = Proofs1},
    State1 = State#state{
        bundles = maps:put(BundleID, Bundle1, Bundles)
    },
    AllSeeded = lists:all(
        fun(#proof{status = Status}) -> Status =:= seeded end,
        maps:values(Proofs1)
    ),
    case AllSeeded of
        true ->
            bundle_complete(Bundle1, State1);
        false ->
            State1
    end.

%% @doc Mark a bundle as complete and remove it from state.
bundle_complete(Bundle, State = #state{opts = Opts}) ->
    ok = dev_bundler_cache:complete_tx(Bundle#bundle.tx, Opts),
    Completion = #{
        <<"bundle-id">> => hb_message:id(Bundle#bundle.tx, signed, Opts),
        <<"bundle-status">> => <<"complete">>
    },
    ElapsedTime =
        timer:now_diff(erlang:timestamp(), Bundle#bundle.start_time) / 1000000,
    ?event(
        bundler_short,
        {bundle_complete,
            {bundle_id, Bundle#bundle.id},
            {timestamp, dev_bundler_task:format_timestamp()},
            {tx, {explicit, hb_message:id(Bundle#bundle.tx, signed, Opts)}},
            {elapsed_time_s, ElapsedTime}
        }
    ),
    notify_waiters(Bundle#bundle.waiters, Completion),
    run_completion_hooks(Bundle, Opts),
    State#state{bundles = maps:remove(Bundle#bundle.id, State#state.bundles)}.

%% @doc Notify callers waiting for a bundle to finish seeding chunks.
notify_waiters(Waiters, Completion) ->
    lists:foreach(
        fun
            (undefined) ->
                ok;
            ({PID, Ref}) ->
                PID ! {bundle_complete, Ref, Completion}
        end,
        Waiters
    ).

%% @doc Execute hooks for each completed bundled item and the full bundle.
run_completion_hooks(Bundle, Opts) ->
    lists:foreach(
        fun({Item, Size}) ->
            hb_hook:on(
                <<"bundled-message-complete">>,
                #{
                    <<"body">> => Item,
                    <<"bundled-size">> => Size
                },
                Opts
            )
        end,
        lists:zip(
            lists:reverse(Bundle#bundle.items),
            lists:reverse(Bundle#bundle.item_sizes)
        )
    ),
    hb_hook:on(
        <<"bundle-complete">>,
        #{
            <<"body">> => Bundle#bundle.tx,
            <<"bundled-size">> => bundle_size(Bundle#bundle.tx, Opts)
        },
        Opts
    ).

%% @doc Calculate the exact byte size of an item inside its bundle.
bundled_item_size(Item, Opts) ->
    TX =
        hb_message:convert(
            Item,
            #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => true },
            <<"structured@1.0">>,
            Opts
        ),
    byte_size(ar_bundles:serialize(TX)).

%% @doc Calculate the byte size of the completed bundle payload.
bundle_size(CommittedTX, Opts) ->
    TX =
        hb_message:convert(
            CommittedTX,
            <<"tx@1.0">>,
            <<"structured@1.0">>,
            Opts
        ),
    case TX#tx.data_size of
        Size when is_integer(Size) -> Size;
        _ -> byte_size(TX#tx.data)
    end.

%% @doc Recover a single bundle and enqueue any follow-up work.
recover_bundle(CommittedTX, Items, State = #state{opts = Opts}) ->
    BundleID = make_ref(),
    Bundle = #bundle{
        id = BundleID,
        items = Items,
        item_sizes = [bundled_item_size(Item, Opts) || Item <- Items],
        status = tx_posted,
        tx = CommittedTX,
        proofs = #{},
        start_time = erlang:timestamp()
    },
    Bundles = State#state.bundles,
    State1 = State#state{
        bundles = maps:put(BundleID, Bundle, Bundles)
    },
    Task = #task{
        bundle_id = BundleID,
        type = build_proofs,
        data = CommittedTX,
        opts = Opts
    },
    enqueue_task(Task, State1).

%%%===================================================================
%%% Tests
%%%===================================================================

%%% Four test cases below (`idle_test', `bundle_dispatch_delay_test',
%%% `dispatch_blocking_test', `exponential_backoff_timing_test') assert
%%% wall-clock timing against the bundler's internal timers. They use
%%% EUnit's plain `_test/0' convention rather than `_test_parallel/0'
%%% so they run sequentially, before the parse_transform-injected
%%% `all_parallel_test_/0' inparallel batch runs the other 20 cases.
%%% Keeping them out of the batch avoids a ~20% flake seen when
%%% `timer:sleep/1' returns late under same-module scheduler pressure.

bundle_count_test_parallel() ->
    test_bundle(#{ <<"bundler-max-items">> => 3 }).

%% @doc The item that would take a bundle past `bundler-max-size' starts the
%% next one: items of 2.5 and 1 chunks go up together the moment a 0.25-chunk
%% item arrives for a 3.6-chunk bundle, and the third waits for its own.
bundle_size_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-size">> => floor(3.6 * ?DATA_CHUNK_SIZE),
            <<"bundler-max-bundle-dispatch-delay">> => 600_000
        }),
        % One signer for all three: an RSA key each timed out under load.
        Signer = ar_wallet:new(),
        Item1 = new_data_item(1, floor(2.5 * ?DATA_CHUNK_SIZE), Signer),
        ?assertMatch({ok, _}, post_data_item(Node, Item1, ClientOpts)),
        Item2 = new_data_item(2, ?DATA_CHUNK_SIZE, Signer),
        ?assertMatch({ok, _}, post_data_item(Node, Item2, ClientOpts)),
        Item3 = new_data_item(3, floor(0.25 * ?DATA_CHUNK_SIZE), Signer),
        ?assertMatch({ok, _}, post_data_item(Node, Item3, ClientOpts)),
        [TX] = hb_mock_server:get_requests(tx, 1, ServerHandle),
        Proofs = hb_mock_server:get_requests(chunk, 4, ServerHandle),
        ?assertEqual(4, length(Proofs)),
        assert_bundle(
            Node, [Item1, Item2], Anchor, Price, TX, Proofs, ClientOpts),
        % The third is queued, not posted: one transaction so far.
        ?assertEqual(1, length(hb_mock_server:get_requests(tx, 1, ServerHandle))),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

%% @doc A bundle's size counts its header: 32 bytes and 64 per item.
bundle_bytes_test() ->
    ?assertEqual(32 + 64 * 3 + 900, bundle_bytes(900, 3)),
    State = #state{ queue = [{x, 100, undefined}], bytes = 100,
        max_size = 32 + 64 * 2 + 200 },
    % A second item of 100 fills the bundle exactly: it joins.
    ?assertEqual([{x, 100, undefined}], (make_room(100, State))#state.queue),
    % One of 101 would take it a byte past: the queue goes first.
    ?assertMatch(#state{ queue = [] },
        make_room(101, State#state{ bundles = #{}, task_queue = queue:new(),
            opts = #{} })).

%% @doc `bundler-key-location' is the wallet that signs bundles, whatever key
%% the caller runs under; a file that is not there is an error, never another
%% wallet.
bundler_key_location_test() ->
    Bundler = ar_wallet:new(),
    Dir = filename:join("/tmp", "bundler-key-" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    File = filename:join(Dir, "bundler-wallet.json"),
    ok = file:write_file(File, ar_wallet:to_json(Bundler)),
    Caller = #{ <<"priv-wallet">> => ar_wallet:new(?EDDSA_KEY_TYPE) },
    Signer = fun(Opts) ->
        hb_util:human_id(ar_wallet:to_address(hb_opts:get(priv_wallet, undefined, server_opts(Opts))))
    end,
    ?assertEqual(hb_util:human_id(ar_wallet:to_address(Bundler)),
        Signer(Caller#{ <<"bundler-key-location">> => list_to_binary(File) })),
    ?assertError(_, server_opts(Caller#{ <<"bundler-key-location">> => <<"/nonexistent/bundler.json">> })),
    file:delete(File).

%% @doc An item pays its share by bytes of a chunk, rounded up.
price_test() ->
    ?assertEqual(3000, price(?DATA_CHUNK_SIZE, 3000)),
    ?assertEqual(1, price(1, 3000)),
    ?assertEqual(1500, price(?DATA_CHUNK_SIZE div 2, 3000)),
    ?assertEqual(6000, price(2 * ?DATA_CHUNK_SIZE, 3000)).

%% @doc Only mined L1 transfers of a positive amount, deep enough, are
%% credits. Each credits the one address its tag names, else its sender.
credits_test() ->
    S = hb_util:human_id(crypto:strong_rand_bytes(32)),
    T = hb_util:human_id(crypto:strong_rand_bytes(32)),
    Sender = hb_util:human_id(crypto:strong_rand_bytes(32)),
    Edge = fun(ID, W, H, Bundled, Tags) ->
        #{ <<"node">> => #{ <<"id">> => ID, <<"quantity">> => #{ <<"winston">> => W },
            <<"owner">> => #{ <<"address">> => Sender },
            <<"block">> => case H of none -> null; _ -> #{ <<"height">> => H } end,
            <<"bundledIn">> => Bundled, <<"tags">> => Tags } }
    end,
    Tag = [#{ <<"name">> => <<"Bundler-Credit">>, <<"value">> => S }],
    Edges = [
        Edge(<<"ok">>, <<"1000">>, 98, null, Tag),
        % A gateway lists a transfer twice: once pending, once mined.
        Edge(<<"ok">>, <<"1000">>, none, null, Tag),
        Edge(<<"ok">>, <<"1000">>, 98, null, Tag),
        Edge(<<"shallow">>, <<"1000">>, 99, null, Tag),
        Edge(<<"unmined">>, <<"1000">>, none, null, Tag),
        Edge(<<"item">>, <<"1000">>, 90, #{ <<"id">> => <<"b">> }, Tag),
        Edge(<<"zero">>, <<"0">>, 90, null, Tag),
        Edge(<<"nonint">>, <<"1e3">>, 90, null, Tag),
        % Turbo's SDK names the address with its own tag.
        Edge(<<"turbo">>, <<"500">>, 90, null,
            [#{ <<"name">> => <<"Turbo-Credit-Destination-Address">>, <<"value">> => T }]),
        % A transfer with no usable tag credits the wallet that sent it.
        Edge(<<"untagged">>, <<"300">>, 90, null, [#{ <<"name">> => <<"App-Name">>, <<"value">> => <<"x">> }]),
        Edge(<<"badtag">>, <<"200">>, 90, null, [#{ <<"name">> => <<"Bundler-Credit">>, <<"value">> => <<"x">> }]),
        Edge(<<"twotags">>, <<"100">>, 90, null, Tag ++ [#{ <<"name">> => <<"Bundler-Credit">>, <<"value">> => T }])
    ],
    ?assertEqual(lists:sort([
        {<<"ok">>, S, 1000}, {<<"turbo">>, T, 500}, {<<"untagged">>, Sender, 300},
        {<<"badtag">>, Sender, 200}, {<<"twotags">>, Sender, 100}
    ]), credits(Edges, 100, 3)),
    % With no sender to fall back on, a transfer without a usable tag credits nobody.
    NoOwner = [ #{ <<"node">> => maps:remove(<<"owner">>, N) } || #{ <<"node">> := N } <- Edges ],
    ?assertEqual([{<<"ok">>, S, 1000}, {<<"turbo">>, T, 500}], credits(NoOwner, 100, 3)).

%% @doc A node uploads its users' items through `arweave@2.9', each in a
%% request the node signs, so the node's balance pays and the users need
%% none. A bundler that refuses an item (402 here) hands it to the next one
%% in `bundler-ans104'.
node_pays_for_its_users_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, <<"12345">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    try
        Funded = fun() ->
            GatewayOpts#{
                <<"bundler-accept">> => <<"funded">>,
                <<"priv-wallet">> => ar_wallet:new(),
                <<"store">> => hb_test_utils:test_store()
            }
        end,
        BundlerOpts = Funded(),
        Bundler = hb_http_server:start_node(BundlerOpts),
        Other = hb_http_server:start_node(Funded()),
        NodeWallet = ar_wallet:new(),
        NodeAddress = hb_util:human_id(ar_wallet:to_address(NodeWallet)),
        NodeOpts = #{
            <<"priv-wallet">> => NodeWallet,
            <<"bundler-ans104">> => [Other, Bundler]
        },
        User = ar_wallet:new(),
        Upload = fun(N) ->
            Item = hb_message:convert(new_data_item(N, 100, User),
                <<"structured@1.0">>, <<"ans104@1.0">>, NodeOpts),
            {hb_client_remote:upload(Item, NodeOpts, <<"ans104@1.0">>),
                hb_message:id(Item, signed, NodeOpts)}
        end,
        % Neither bundler holds a balance for the node yet.
        ?assertMatch({{error, _}, _}, Upload(1)),
        ?assertEqual([], dev_bundler_cache:list_item_ids(BundlerOpts)),
        ok = credit(<<"transfer">>, NodeAddress, 1_000_000_000, BundlerOpts),
        {Res, ID} = Upload(2),
        ?assertMatch({ok, _}, Res),
        ?assertEqual([ID], dev_bundler_cache:list_item_ids(BundlerOpts)),
        ?assert(dev_bundler_cache:balance(NodeAddress, BundlerOpts) < 1_000_000_000),
        ?assertEqual(0, dev_bundler_cache:balance(
            hb_util:human_id(ar_wallet:to_address(User)), BundlerOpts)),
        % An unsigned request names no payer: the item's signer pays, and has
        % nothing.
        ?assertMatch({error, #{ <<"status">> := 402 }},
            post_data_item(Bundler, new_data_item(3, 100, User), #{})),
        ok
    after
        stop_test_servers(ServerHandle)
    end.

%% @doc A deposit credits its amount less the fee, rounded down; a fee
%% outside 0-99 credits nothing.
fee_test() ->
    ?assertEqual(700, net(1000, 30)),
    ?assertEqual(1000, net(1000, 0)),
    ?assertEqual(6, net(9, 30)),
    ?assertEqual(30, fee_percent(#{ <<"bundler-fee-percent">> => <<"30">> })),
    ?assertEqual(0, fee_percent(#{})),
    ?assertError(_, fee_percent(#{ <<"bundler-fee-percent">> => 100 })),
    ?assertError(_, fee_percent(#{ <<"bundler-fee-percent">> => -1 })).

%% @doc The endpoint is open to anyone who paid: a stranger with no balance
%% is refused 402 with nothing cached; once funded, its items are taken; a
%% forged item is refused 400 (the HTTP server checks every signature).
open_to_funded_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, <<"12345">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    try
        Opts = GatewayOpts#{
            <<"bundler-accept">> => <<"funded">>,
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        },
        Node = hb_http_server:start_node(Opts),
        Wallet = ar_wallet:new(),
        Address = hb_util:human_id(ar_wallet:to_address(Wallet)),
        ?assertMatch({error, #{ <<"status">> := 402 }},
            post_data_item(Node, new_data_item(1, 100, Wallet), #{})),
        Forged = (new_data_item(2, 100, Wallet))#tx{ data = <<"changed">> },
        ?assertMatch({error, #{ <<"status">> := 400 }}, post_data_item(Node, Forged, #{})),
        ?assertEqual([], dev_bundler_cache:list_item_ids(Opts)),
        ok = credit(<<"transfer">>, Address, 1_000_000_000, Opts),
        ?assertMatch({ok, _}, post_data_item(Node, new_data_item(3, 100, Wallet), #{})),
        ?assertMatch({error, #{ <<"status">> := 400 }}, post_data_item(Node, Forged, #{})),
        % Another stranger is still refused.
        ?assertMatch({error, #{ <<"status">> := 402 }},
            post_data_item(Node, new_data_item(4, 100), #{})),
        {ok, Spend} = spend(#{}, #{}, Opts),
        ?assertEqual(0, maps:get(<<"fee-percent">>, Spend)),
        ?assert(maps:get(<<"owed">>, Spend) < 1_000_000_000),
        ok
    after
        stop_test_servers(ServerHandle)
    end.

%% @doc `balance' gives an address's balance with the terms it is funded on,
%% the terms alone without an address, and 400 for anything else.
balance_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, <<"3000">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    try
        Bundler = ar_wallet:new(),
        Opts = GatewayOpts#{
            <<"bundler-accept">> => <<"funded">>,
            <<"priv-wallet">> => Bundler,
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-fee-percent">> => 30
        },
        Node = hb_http_server:start_node(Opts),
        Address = hb_util:human_id(ar_wallet:to_address(ar_wallet:new())),
        Get = fun(Key, Msg) -> hb_ao:get(Key, Msg, #{}) end,
        {ok, Terms} = hb_http:get(Node, <<"/~bundler@1.0/balance">>, #{}),
        ?assertEqual(hb_util:human_id(ar_wallet:to_address(Bundler)), Get(<<"wallet">>, Terms)),
        ?assertEqual(<<"Bundler-Credit">>, Get(<<"credit-tag">>, Terms)),
        ?assertEqual(30, hb_util:int(Get(<<"fee-percent">>, Terms))),
        ?assertEqual(3, hb_util:int(Get(<<"confirmations">>, Terms))),
        % The chunk price is cached node-wide, so another test's may be read.
        ?assert(hb_util:int(Get(<<"chunk-price">>, Terms)) > 0),
        ?assertEqual(not_found, hb_ao:get(<<"balance">>, Terms, not_found, #{})),
        Path = <<"/~bundler@1.0/balance?address=", Address/binary>>,
        {ok, Zero} = hb_http:get(Node, Path, #{}),
        ?assertEqual(0, hb_util:int(Get(<<"balance">>, Zero))),
        ok = credit(<<"transfer">>, Address, 700, Opts),
        {ok, Funded} = hb_http:get(Node, Path, #{}),
        ?assertEqual(700, hb_util:int(Get(<<"balance">>, Funded))),
        ?assertEqual(Address, Get(<<"address">>, Funded)),
        ?assertMatch({error, _},
            hb_http:get(Node, <<"/~bundler@1.0/balance?address=nope">>, #{})),
        ok
    after
        stop_test_servers(ServerHandle)
    end.

%% @doc A top-up moves the node's AR, so only a request the operator signed,
%% of type `bundler-topup', with `created' and the node's own wallet as
%% `from', sends anything; a copy of it sent again moves nothing. The
%% transfer goes to the wallet the bundler names, from the node's wallet,
%% tagged with the address credited, and values are read only from the
%% signed keys.
topup_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, <<"3000">>},
        price_target => {200, <<"5000">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    try
        % Transfers are posted to the gateway deposits are read from.
        Base = GatewayOpts#{
            <<"bundler-accept">> => <<"funded">>,
            <<"bundler-credit-gateway">> => maps:get(<<"gateway">>, GatewayOpts)
        },
        Addr = fun(W) -> hb_util:human_id(ar_wallet:to_address(W)) end,
        BundlerWallet = ar_wallet:new(),
        BundlerNode = hb_http_server:start_node(Base#{
            <<"priv-wallet">> => BundlerWallet,
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-fee-percent">> => 30
        }),
        Owner = ar_wallet:new(),
        Stranger = ar_wallet:new(),
        NodeWallet = ar_wallet:new(),
        From = Addr(NodeWallet),
        Node = hb_http_server:start_node(Base#{
            <<"priv-wallet">> => NodeWallet,
            <<"store">> => hb_test_utils:test_store(),
            <<"operator">> => hb_test_utils:committer(Owner),
            % The first bundler in the list is the one paid.
            <<"bundler-ans104">> => [BundlerNode, <<"https://up.arweave.net:443">>]
        }),
        Sign = fun(Signer, Fields) ->
            hb_message:commit(Fields#{ <<"path">> => <<"/~bundler@1.0/topup">> },
                #{ <<"priv-wallet">> => Signer })
        end,
        Topup = fun(Signer, Fields) -> hb_http:post(Node, Sign(Signer, Fields), #{}) end,
        Fields = #{
            <<"type">> => <<"bundler-topup">>,
            <<"amount">> => <<"1000000">>,
            <<"from">> => From,
            <<"created">> => <<"1">>
        },
        Refused = fun(Status, Res) -> ?assertMatch({error, #{ <<"status">> := Status }}, Res) end,
        Refused(403, Topup(Stranger, Fields)),
        Refused(403, Topup(Owner, Fields#{ <<"type">> => <<"node-message">> })),
        Refused(403, hb_http:post(Node, Fields#{ <<"path">> => <<"/~bundler@1.0/topup">> }, #{})),
        Refused(400, Topup(Owner, maps:remove(<<"created">>, Fields))),
        Refused(400, Topup(Owner, Fields#{ <<"amount">> => <<"0">> })),
        Refused(409, Topup(Owner, Fields#{ <<"from">> => Addr(Stranger) })),
        Refused(409, Topup(Owner, Fields#{ <<"wallet">> => Addr(Stranger) })),
        ?assertEqual([], hb_mock_server:get_requests(tx, 1, ServerHandle, 200)),
        % An unsigned `for' is not read: the node's own address is credited.
        Signed = Sign(Owner, Fields#{ <<"created">> => <<"5">>,
            <<"wallet">> => Addr(BundlerWallet) }),
        {ok, Res} = hb_http:post(Node, Signed#{ <<"for">> => Addr(Stranger) }, #{}),
        Get = fun(Key) -> hb_ao:get(Key, Res, #{}) end,
        ?assertEqual(From, Get(<<"for">>)),
        ?assertEqual(Addr(BundlerWallet), Get(<<"wallet">>)),
        ?assertEqual(700000, hb_util:int(Get(<<"credits">>))),
        ?assertEqual(30, hb_util:int(Get(<<"fee-percent">>))),
        [TXReq] = hb_mock_server:get_requests(tx, 1, ServerHandle),
        TX = ar_tx:json_struct_to_tx(hb_json:decode(maps:get(<<"body">>, TXReq))),
        ?assert(ar_tx:verify(TX)),
        ?assertEqual(Get(<<"transfer">>), hb_util:human_id(TX#tx.id)),
        ?assertEqual(ar_wallet:to_address(BundlerWallet), TX#tx.target),
        ?assertEqual(ar_wallet:to_address(NodeWallet),
            ar_wallet:to_address(TX#tx.owner, TX#tx.signature_type)),
        ?assertEqual(1000000, TX#tx.quantity),
        ?assertEqual(5000, TX#tx.reward),
        ?assertEqual([{<<"Bundler-Credit">>, From}], TX#tx.tags),
        % The same request again moves nothing.
        Refused(403, hb_http:post(Node, Signed, #{})),
        % A later one may name the bundler and the address credited.
        {ok, Res2} = Topup(Owner, Fields#{ <<"created">> => <<"6">>,
            <<"bundler">> => BundlerNode, <<"for">> => Addr(Stranger) }),
        ?assertEqual(Addr(Stranger), hb_ao:get(<<"for">>, Res2, #{})),
        [_, TXReq2] = hb_mock_server:get_requests(tx, 2, ServerHandle),
        TX2 = ar_tx:json_struct_to_tx(hb_json:decode(maps:get(<<"body">>, TXReq2))),
        ?assertEqual([{<<"Bundler-Credit">>, Addr(Stranger)}], TX2#tx.tags),
        ok
    after
        stop_test_servers(ServerHandle)
    end.

%% @doc The Turbo-shaped keys, over HTTP as Turbo's SDK meets them through a
%% proxy: info names the deposit wallet; a price is quoted per byte and per
%% deposit; an unfunded item is 402; a deposit posted by its ID is 202 until
%% mined deep enough, then credited once, to its sender when untagged; then
%% an item is taken with a receipt, and taken again for nothing.
turbo_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        % A chunk at 262144 winston: a byte costs one.
        price => {200, integer_to_binary(?DATA_CHUNK_SIZE)},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    Payer = ar_wallet:new(),
    PayerAddr = hb_util:human_id(ar_wallet:to_address(Payer)),
    Deposit = hb_util:human_id(crypto:strong_rand_bytes(32)),
    Looks = atomics:new(1, []),
    % The deposit is unmined at the first look by ID, mined after; the
    % background poll (no IDs) sees nothing, so only the claim credits it.
    GraphQL = fun(#{ <<"body">> := Body }) ->
        Edges =
            case hb_json:decode(Body) of
                #{ <<"variables">> := #{ <<"i">> := [Deposit] } } ->
                    Block = case atomics:add_get(Looks, 1, 1) of
                        1 -> null;
                        _ -> #{ <<"height">> => 90 }
                    end,
                    [#{ <<"cursor">> => <<"c">>, <<"node">> => #{
                        <<"id">> => Deposit,
                        <<"owner">> => #{ <<"address">> => PayerAddr },
                        <<"quantity">> => #{ <<"winston">> => <<"1000000000">> },
                        <<"tags">> => [], <<"block">> => Block, <<"bundledIn">> => null } }];
                _ -> []
            end,
        {200,
            hb_json:encode(#{ <<"data">> => #{ <<"transactions">> => #{
                <<"edges">> => Edges, <<"pageInfo">> => #{ <<"hasNextPage">> => false } } } })}
    end,
    {ok, ChainURL, ChainHandle} = hb_mock_server:start([
        {"/height", height, {200, <<"100">>}},
        {"/graphql", graphql, GraphQL}
    ]),
    try
        Bundler = ar_wallet:new(),
        Node = hb_http_server:start_node(GatewayOpts#{
            <<"bundler-accept">> => <<"funded">>,
            <<"priv-wallet">> => Bundler,
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-fee-percent">> => 30,
            <<"bundler-credit-gateway">> => ChainURL
        }),
        Call = fun(Method, Path, Headers, Body) ->
            URL = hb_util:list(<<Node/binary, "~bundler@1.0/", Path/binary>>),
            Request = case Method of
                get -> {URL, Headers};
                post -> {URL, Headers, proplists:get_value("content-type", Headers), Body}
            end,
            {ok, {{_, Status, _}, RespHeaders, RespBody}} =
                httpc:request(Method, Request, [{timeout, 30000}], [{body_format, binary}]),
            JSON = case proplists:get_value("content-type", RespHeaders) of
                "application/json" ++ _ -> hb_json:decode(RespBody);
                _ -> RespBody
            end,
            {Status, JSON}
        end,
        Get = fun(Path) -> Call(get, Path, [], <<>>) end,
        PostItem = fun(Item) ->
            Call(post, <<"turbo-tx">>, [{"content-type", "application/ans104"}],
                ar_bundles:serialize(Item))
        end,
        Claim = fun(ID) ->
            Call(post, <<"turbo-account">>, [{"content-type", "application/json"}],
                hb_json:encode(#{ <<"tx_id">> => ID }))
        end,
        {200, Info} = Get(<<"turbo-info">>),
        ?assertMatch(#{ <<"addresses">> := #{ <<"arweave">> := _ } }, Info),
        ?assertEqual(hb_util:human_id(ar_wallet:to_address(Bundler)),
            maps:get(<<"arweave">>, maps:get(<<"addresses">>, Info))),
        % The chunk price is cached node-wide: price by the one this node reads.
        {200, Terms} = Call(get, <<"balance">>, [{"accept", "application/json"}], <<>>),
        ChunkPrice = hb_util:int(maps:get(<<"chunk-price">>, Terms)),
        Quote = integer_to_binary(price(1000, ChunkPrice)),
        ?assertMatch({200, #{ <<"winc">> := Quote, <<"adjustments">> := [] }},
            Get(<<"turbo-price?bytes=1000">>)),
        ?assertMatch({200, #{ <<"winc">> := <<"700">>, <<"actualPaymentAmount">> := <<"1000">> }},
            Get(<<"turbo-price?winston=1000">>)),
        Balance = fun() ->
            {200, B} = Get(<<"turbo-account?address=", PayerAddr/binary>>),
            maps:get(<<"winc">>, B)
        end,
        ?assertEqual(<<"0">>, Balance()),
        Item = new_data_item(1, 1000, Payer),
        ?assertMatch({402, _}, PostItem(Item)),
        ?assertMatch({404, _}, Claim(hb_util:human_id(crypto:strong_rand_bytes(32)))),
        ?assertMatch({400, _}, Claim(<<"nope">>)),
        ?assertMatch({202, #{ <<"pendingTransaction">> := #{ <<"transactionId">> := Deposit } }},
            Claim(Deposit)),
        ?assertEqual(<<"0">>, Balance()),
        {200, Credited} = Claim(Deposit),
        ?assertMatch(#{ <<"creditedTransaction">> := #{
            <<"destinationAddress">> := PayerAddr,
            <<"winstonCreditAmount">> := <<"700000000">>,
            <<"blockHeight">> := 90 } }, Credited),
        ?assertEqual(<<"700000000">>, Balance()),
        % Posted again, it credits nothing more.
        ?assertMatch({200, _}, Claim(Deposit)),
        ?assertEqual(<<"700000000">>, Balance()),
        {200, Receipt} = PostItem(Item),
        ID = hb_util:human_id(Item#tx.id),
        ?assertMatch(#{ <<"id">> := ID, <<"owner">> := PayerAddr,
            <<"dataCaches">> := [], <<"fastFinalityIndexes">> := [] }, Receipt),
        Charged = binary_to_integer(maps:get(<<"winc">>, Receipt)),
        % The whole item is charged, headers included.
        ?assert(Charged > price(1000, ChunkPrice)),
        ?assertEqual(integer_to_binary(700000000 - Charged), Balance()),
        ?assertMatch({200, #{ <<"id">> := ID, <<"winc">> := <<"0">> }}, PostItem(Item)),
        ?assertEqual(integer_to_binary(700000000 - Charged), Balance()),
        ok
    after
        hb_mock_server:stop(ChainHandle),
        stop_test_servers(ServerHandle)
    end.

%% @doc A node whose bundler wallet is its own cannot fund itself: the
%% transfer would be refused by the network, so it is refused here first.
topup_same_wallet_test_parallel() ->
    {ServerHandle, GatewayOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, <<"3000">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }),
    try
        Owner = ar_wallet:new(),
        NodeWallet = ar_wallet:new(),
        Node = hb_http_server:start_node(GatewayOpts#{
            <<"bundler-accept">> => <<"funded">>,
            <<"priv-wallet">> => NodeWallet,
            <<"store">> => hb_test_utils:test_store(),
            <<"operator">> => hb_test_utils:committer(Owner)
        }),
        Req = hb_message:commit(#{
            <<"path">> => <<"/~bundler@1.0/topup">>,
            <<"type">> => <<"bundler-topup">>,
            <<"bundler">> => Node,
            <<"amount">> => <<"1000">>,
            <<"from">> => hb_util:human_id(ar_wallet:to_address(NodeWallet)),
            <<"created">> => <<"1">>
        }, #{ <<"priv-wallet">> => Owner }),
        ?assertMatch({error, #{ <<"status">> := 409 }}, hb_http:post(Node, Req, #{})),
        ?assertEqual([], hb_mock_server:get_requests(tx, 1, ServerHandle, 200)),
        ok
    after
        stop_test_servers(ServerHandle)
    end.

bundle_dispatch_delay_test() ->
    test_bundle(#{ <<"bundler-max-bundle-dispatch-delay">> => 3000 }).

nested_bundle_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    % NodeOpts redirects arweave gateway requests to the mock server.
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)}
        }
    ),
    try
        ClientOpts = #{},
        NodeOpts2 = maps:merge(NodeOpts, #{ <<"bundler-max-items">> => 3 }),
        Node = hb_http_server:start_node(NodeOpts2#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        }),
        %% Upload 3 data items across 4 chunks.
        Item1 = new_data_item(1, floor(2.5 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item1, ClientOpts)),
        Item2 = new_data_item(2, ?DATA_CHUNK_SIZE),
        ?assertMatch({ok, _}, post_data_item(Node, Item2, ClientOpts)),
        Item3 = new_data_item(3, floor(0.25 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item3, ClientOpts)),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        %% Wait for expected chunks
        Proofs = hb_mock_server:get_requests(chunk, 4, ServerHandle),
        ?assertEqual(4, length(Proofs)),
        assert_bundle(
            Node,
            [Item1, Item2, Item3], Anchor, Price, hd(TXs), Proofs, ClientOpts),
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

%% @doc End-to-end bundler test for a nested dataitem where the parent
%% has bundle=false. The child is posted on its own first: it is signed with
%% `httpsig@1.0' alone, so the bundler refuses it, and a plain data item
%% takes its slot.
nested_unbundled_bundle_child_posted_test_parallel() ->
    run_nested_unbundled_bundle_test(child_posted).

%% @doc Like `nested_inlined_bundle_child_posted_test_parallel/0', but the
%% child is never posted on its own.
nested_unbundled_bundle_child_not_posted_test_parallel() ->
    run_nested_unbundled_bundle_test(child_not_posted).

run_nested_unbundled_bundle_test(Variant) ->
    Anchor = rand:bytes(32),
    Price = 12345,
    % NodeOpts redirects arweave gateway requests to the mock server.
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)}
        }
    ),
    try
        ClientOpts = #{ <<"priv-wallet">> => ar_wallet:new() },
        NodeOpts2 = maps:merge(NodeOpts, #{ <<"bundler-max-items">> => 3 }),
        Node = hb_http_server:start_node(NodeOpts2#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        }),
        %% Child: an `httpsig@1.0'-signed message
        Child = hb_message:commit(
            #{
                <<"event">> => <<"is_admissible">>,
                <<"reference">> => <<"ref-value">>,
                <<"status-class">> => <<"success">>
            },
            ClientOpts,
            #{ <<"device">> => <<"httpsig@1.0">> }
        ),
        ?assert(hb_message:verify(Child, all, ClientOpts)),
        %% Parent: signed with `ans104@1.0' and `bundle' => false, so the
        %% child is offloaded as a link in the parent's committed form.
        Parent = hb_message:commit(
            #{
                <<"data-protocol">> => <<"ao">>,
                <<"type">> => <<"Assignment">>,
                <<"body">> => Child
            },
            ClientOpts,
            #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => false }
        ),
        ?assert(hb_message:verify(Parent, all, ClientOpts)),
        %% Post the first bundle slot (per `Variant'), then the nested
        %% parent, then a plain data item.
        ?assertMatch({ok, _}, post_first_item(Node, Variant, Child, ClientOpts)),
        ?assertMatch({ok, _}, post_structured_item(Node, Parent, ClientOpts)),
        ?assertMatch({ok, _},
            post_data_item(Node, new_data_item(2, 10), ClientOpts)),
        %% The three items bundle into a single transaction.
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        Proofs = hb_mock_server:get_requests(chunk, 1, ServerHandle),
        ?assert(length(Proofs) >= 1),
        %% Reconstitute the bundle TX and verify it carries three valid items.
        TX = reconstitute_tx(hd(TXs), Proofs),
        ?event(debug_test, {tx, TX}),
        ?assert(ar_tx:verify(TX)),
        ?assertEqual(Anchor, TX#tx.anchor),
        ?assertEqual(Price, TX#tx.reward),
        Bundle = ar_bundles:deserialize(TX),
        ?assertEqual(3, maps:size(Bundle#tx.data)),
        %% Each bundled item must still verify once decoded back to
        %% `structured@1.0'.
        maps:foreach(
            fun(_Key, BundledItem) ->
                Structured = hb_message:convert(
                    BundledItem,
                    <<"structured@1.0">>,
                    <<"ans104@1.0">>,
                    ClientOpts
                ),
                ?assert(hb_message:verify(Structured, all, ClientOpts))
            end,
            Bundle#tx.data
        ),
        %% The bundle TX must convert to `structured@1.0' and verify, then
        %% round-trip back to `tx@1.0' without inflating its data.
        TXStructured = hb_message:convert(
            TX, <<"structured@1.0">>, <<"tx@1.0">>, ClientOpts),
        ?assert(hb_message:verify(TXStructured, all, ClientOpts)),
        TXRoundtrip = hb_message:convert(
            TXStructured, <<"tx@1.0">>, <<"structured@1.0">>, ClientOpts),
        ?assertEqual(byte_size(TX#tx.data), byte_size(TXRoundtrip#tx.data)),
        ?assert(ar_tx:verify(TXRoundtrip)),
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

post_first_item(Node, child_posted, Child, ClientOpts) ->
    ?assertMatch(
        {error, #{ <<"status">> := 400, <<"details">> := <<"unsigned-item">> }},
        post_structured_item(Node, Child, ClientOpts)
    ),
    post_data_item(Node, new_data_item(1, 10), ClientOpts);
post_first_item(Node, child_not_posted, _Child, ClientOpts) ->
    post_data_item(Node, new_data_item(1, 10), ClientOpts).

price_error_test_parallel() ->
    test_api_error(#{
        price => {500, <<"error">>},
        tx_anchor => {200, hb_util:encode(rand:bytes(32))}
    }).

anchor_error_test_parallel() ->
    test_api_error(#{
        price => {200, <<"12345">>},
        tx_anchor => {500, <<"error">>}
    }).

tx_error_test_parallel() ->
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            tx => {400, <<"Transaction verification failed.">>},
            price => {200, <<"12345">>},
            tx_anchor => {200, hb_util:encode(rand:bytes(32))}
        }
    ),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1
        }),
        Item1 = new_data_item(1, floor(2.5 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item1, ClientOpts)),
        % After a tx request fails it should be retried indefinitely. We'll
        % wait for a few retries then continue.
        TXs = hb_mock_server:get_requests(tx, 2, ServerHandle),
        ?assert(length(TXs) >= 2),
        Chunks = hb_mock_server:get_requests(chunk, 1, ServerHandle, 500),
        ?assertEqual([], Chunks),
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

unsigned_dataitem_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    % NodeOpts redirects arweave gateway requests to the mock server.
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)}
        }
    ),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"debug-print">> => false
        }),
        Item = #tx{
                data = <<"testdata">>,
                tags = [{<<"tag1">>, <<"value1">>}]
            },
        Response = post_data_item(Node, Item, ClientOpts),
        ?assertMatch(
            {error, #{
                <<"status">> := 400,
                <<"error">> := <<"invalid-item">>,
                <<"details">> := <<"unsigned-item">>
            }},
            Response),
        % The server functions are not keys, so a client cannot start a server.
        ?assertEqual({error, not_found},
            hb_http:get(Node, <<"/~bundler@1.0/ensure-server">>, ClientOpts))
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

idle_test() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)}
        }
    ),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"bundler-max-idle-time">> => 400,
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        }),
        % Test posting each of the supported signature types
        RSAWallet = ar_wallet:new({rsa, 65537}),
        EdDSAWallet = ar_wallet:new({eddsa, ed25519}),
        EthereumWallet = ar_wallet:new(ethereum),
        ItemSize = floor(1.5 * ?DATA_CHUNK_SIZE),
        Item1 = new_data_item(1, ItemSize, RSAWallet),
        Item2 = new_data_item(2, ItemSize, EdDSAWallet),
        {ok, SolanaBin} =
            file:read_file(<<"test/arbundles.js/ans104-item-solana.bin">>),
        Item3 = ar_bundles:deserialize(SolanaBin),
        Item4 = new_data_item(4, ItemSize, EthereumWallet),
        Items = [Item1, Item2, Item3, Item4],
        lists:foreach(
            fun(Item) ->
                ?event(debug_test, {posting_item, Item}),
                ?assertMatch({ok, _}, post_data_item(Node, Item, ClientOpts))
            end,
            Items
        ),
        timer:sleep(150),
        ?assertEqual(0, length(hb_mock_server:get_requests(tx, 0, ServerHandle))),
        ?assertEqual(0, length(hb_mock_server:get_requests(chunk, 0, ServerHandle))),
        timer:sleep(300),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        %% 2x 1.5 chunk items + 1 small solana item + 1.5 Ethereum = 5 chunks
        ExpectedChunks = 5,
        Proofs = hb_mock_server:get_requests(
            chunk, ExpectedChunks, ServerHandle),
        ?assertEqual(ExpectedChunks, length(Proofs)),
        assert_bundle(
            Node, Items, Anchor, Price, hd(TXs), Proofs, ClientOpts),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

dispatch_blocking_test() ->
    BlockTime = 500,
    Anchor = rand:bytes(32),
    Price = 12345,
    % NodeOpts redirects arweave gateway requests to the mock server.
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)},
            tx => fun(_Req) ->
                timer:sleep(BlockTime),
                {200, <<"Transaction posted">>}
            end
        }
    ),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 3
        }),
        %% Upload 4 data items and time each post
        Item1 = new_data_item(1, 10),
        {Time1, {ok, _}} =
            timer:tc(fun() -> post_data_item(Node, Item1, ClientOpts) end),
        Item2 = new_data_item(2, 10),
        {Time2, {ok, _}} = 
            timer:tc(fun() -> post_data_item(Node, Item2, ClientOpts) end),
        Item3 = new_data_item(3, 10),
        {Time3, {ok, _}} =
            timer:tc(fun() -> post_data_item(Node, Item3, ClientOpts) end),
        Item4 = new_data_item(4, 10),
        {Time4, {ok, _}} =
            timer:tc(fun() -> post_data_item(Node, Item4, ClientOpts) end),
        %% Assert that the 4th item takes at most twice the slowest of
        %% the first 3. This verifies that we aren't blocking on the tx
        %% bundle dispatching.
        Slowest = lists:max([Time1, Time2, Time3]),
        ?event(debug_test, {post_times,
            {item1, Time1}, {item2, Time2}, {item3, Time3}, {item4, Time4},
            {slowest, Slowest}, {max_allowed, 2 * Slowest}
        }),
        ?assert(Time4 =< 2 * Slowest),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        %% Wait for expected chunks
        Proofs = hb_mock_server:get_requests(chunk, 1, ServerHandle),
        ?assertEqual(1, length(Proofs)),
        assert_bundle(
            Node,
            [Item1, Item2, Item3],
            Anchor, Price, hd(TXs), Proofs, ClientOpts),
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

%% @doc Test that items are recovered and posted while respecting the
%% max_items limit.
recover_respects_max_items_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        % Use max_items of 3, so 10 items should dispatch as 3+3+3+1
        MaxItems = 3,
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => MaxItems
        },
        % Create and cache 10 unbundled items
        NumItems = 10,
        lists:foreach(
            fun(I) ->
                Item = hb_message:convert(
                    new_data_item(I, 10),
                    <<"structured@1.0">>,
                    <<"ans104@1.0">>,
                    Opts
                ),
                ok = dev_bundler_cache:write_item(Item, Opts)
            end,
            lists:seq(1, NumItems)
        ),
        % Start the node and bundler server (which recovers unbundled items)
        hb_http_server:start_node(Opts),
        ensure_server(Opts),        
        % Should dispatch 3 bundles and leave one item in the queue
        TXs = hb_mock_server:get_requests(tx, 3, ServerHandle),
        ?assertEqual(3, length(TXs)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

complete_task_sequence_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    Zone = ar_wallet:new(),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"identities">> =>
                #{ <<"zone">> => #{ <<"priv-wallet">> => Zone } },
            <<"bundler-identity">> => <<"zone">>,
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 2,
            <<"retry-base-delay-ms">> => 100,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [
            new_structured_data_item(1, 10, Opts),
            new_structured_data_item(2, 10, Opts)
        ],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        Proofs = hb_mock_server:get_requests(chunk, 1, ServerHandle),
        ?assertEqual(1, length(Proofs)),
        State = get_state(Opts),
        ?assertNotEqual(undefined, State),
        ?assertNotEqual(timeout, State),
        % The server signs bundles with the wallet of the configured identity.
        ?assertEqual(
            hb_opts:address(#{ <<"priv-wallet">> => Zone }),
            hb_opts:address(State#state.opts)
        ),
        Workers = State#state.workers,
        IdleWorkers = [
            PID
            || {PID, Status} <- maps:to_list(Workers), Status =:= idle
        ],
        ?assertEqual(maps:size(Workers), length(IdleWorkers)),
        Queue = State#state.task_queue,
        ?assert(queue:is_empty(Queue)),
        Bundles = State#state.bundles,
        ?assertEqual(0, maps:size(Bundles)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

await_bundle_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    Parent = self(),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        chunk => fun(_Req) ->
            Parent ! {chunk_started, self()},
            receive release_chunk -> ok end,
            {200, <<"OK">>}
        end,
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1
        }),
        Item = new_data_item(1, 10),
        StructuredItem = hb_message:convert(
            Item,
            <<"structured@1.0">>,
            <<"ans104@1.0">>,
            ClientOpts
        ),
        AwaitReq = #{
            <<"path">> => <<"/~bundler@1.0/tx">>,
            <<"bundler-subject">> => <<"body">>,
            <<"await">> => true,
            <<"body">> => StructuredItem
        },
        spawn_link(fun() ->
            Result = hb_http:post(Node, AwaitReq, ClientOpts),
            Parent ! {await_bundle_result, Result}
        end),
        ChunkHandler =
            receive
                {chunk_started, PID} -> PID
            end,
        receive
            {await_bundle_result, _EarlyResult} ->
                error(await_bundle_returned_before_chunks_seeded)
        after 50 ->
            ok
        end,
        ChunkHandler ! release_chunk,
        Result =
            receive
                {await_bundle_result, AwaitResult} -> AwaitResult
            end,
        ?assertMatch(
            {ok, #{
                <<"bundle-id">> := _,
                <<"bundle-status">> := <<"complete">>
            }},
            Result
        ),
        ?assertEqual(
            1,
            length(hb_mock_server:get_requests(chunk, 1, ServerHandle))
        ),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

recover_bundles_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        chunk => fun(_Req) ->
            timer:sleep(250),
            {200, <<"OK">>}
        end,
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        },
        hb_http_server:start_node(Opts),
        Item1 = new_structured_data_item(1, 10, Opts),
        Item2 = new_structured_data_item(2, 10, Opts),
        Item3 = new_structured_data_item(3, 10, Opts),
        ok = dev_bundler_cache:write_item(Item1, Opts),
        ok = dev_bundler_cache:write_item(Item2, Opts),
        ok = dev_bundler_cache:write_item(Item3, Opts),
        TX = dev_bundler_task:data_items_to_tx(
            lists:reverse([Item1, Item2, Item3]), Opts),
        CommittedTX = hb_message:convert(
            TX, <<"structured@1.0">>, <<"tx@1.0">>, Opts),
        ok = dev_bundler_cache:write_tx(CommittedTX, [Item1, Item2, Item3], Opts),
        Item4 = new_structured_data_item(4, 10, Opts),
        ok = dev_bundler_cache:write_item(Item4, Opts),
        TX2 = dev_bundler_task:data_items_to_tx(
            lists:reverse([Item4]), Opts),
        CommittedTX2 = hb_message:convert(
            TX2, <<"structured@1.0">>, <<"tx@1.0">>, Opts),
        ok = dev_bundler_cache:write_tx(CommittedTX2, [Item4], Opts),
        ok = dev_bundler_cache:complete_tx(CommittedTX2, Opts),
        ensure_server(Opts),
        State = get_state(Opts),
        ?assertNotEqual(undefined, State),
        ?assertNotEqual(timeout, State),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle, 200),
        ?assertEqual([], TXs),
        ?assert(
            hb_util:wait_until(
                fun() ->
                    dev_bundler_cache:load_bundle_states(Opts) =:= []
                end,
                2000
            )
        ),
        FinalState = get_state(Opts),
        ?assertEqual(0, maps:size(FinalState#state.bundles)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

post_tx_price_failure_retry_test_parallel() ->
    Anchor = rand:bytes(32),
    FailCount = 3,
    setup_test_counter(price_attempts_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => fun(_Req) ->
            Count = increment_test_counter(price_attempts_counter) - 1,
            case Count < FailCount of
                true -> {500, <<"error">>};
                false -> {200, <<"12345">>}
            end
        end,
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 50,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        FinalCount = get_test_counter(price_attempts_counter),
        ?assertEqual(FailCount + 1, FinalCount),
        ok
    after
        cleanup_test_counter(price_attempts_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

post_tx_anchor_failure_retry_test_parallel() ->
    Price = 12345,
    FailCount = 3,
    setup_test_counter(anchor_attempts_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => fun(_Req) ->
            Count = increment_test_counter(anchor_attempts_counter) - 1,
            case Count < FailCount of
                true -> {500, <<"error">>};
                false -> {200, hb_util:encode(rand:bytes(32))}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 50,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        FinalCount = get_test_counter(anchor_attempts_counter),
        ?assertEqual(FailCount + 1, FinalCount),
        ok
    after
        cleanup_test_counter(anchor_attempts_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

post_tx_post_failure_retry_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    FailCount = 4,
    setup_test_counter(tx_attempts_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        tx => fun(_Req) ->
            Count = increment_test_counter(tx_attempts_counter) - 1,
            case Count < FailCount of
                true -> {400, <<"Transaction verification failed">>};
                false -> {200, <<"OK">>}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 50,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, FailCount + 1, ServerHandle),
        ?assertEqual(FailCount + 1, length(TXs)),
        FinalCount = get_test_counter(tx_attempts_counter),
        ?assertEqual(FailCount + 1, FinalCount),
        ok
    after
        cleanup_test_counter(tx_attempts_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

post_proof_failure_retry_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    FailCount = 2,
    setup_test_counter(chunk_attempts_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        chunk => fun(_Req) ->
            Count = increment_test_counter(chunk_attempts_counter) - 1,
            case Count < FailCount of
                true -> {500, <<"error">>};
                false -> {200, <<"OK">>}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 50,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [new_structured_data_item(1, floor(4.5 * ?DATA_CHUNK_SIZE), Opts)],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        Chunks = hb_mock_server:get_requests(chunk, FailCount + 5, ServerHandle),
        ?assertEqual(FailCount + 5, length(Chunks)),
        FinalCount = get_test_counter(chunk_attempts_counter),
        ?assertEqual(FailCount + 5, FinalCount),
        ok
    after
        cleanup_test_counter(chunk_attempts_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

rapid_dispatch_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        tx => fun(_Req) ->
            timer:sleep(100),
            {200, <<"OK">>}
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"bundler-workers">> => 3
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        lists:foreach(
            fun(I) ->
                Items = [new_structured_data_item(I, 10, Opts)],
                submit_test_items(Items, Opts)
            end,
            lists:seq(1, 10)
        ),
        TXs = hb_mock_server:get_requests(tx, 10, ServerHandle),
        ?assertEqual(10, length(TXs)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

one_bundle_fails_others_continue_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    setup_test_counter(mixed_attempts_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        tx => fun(_Req) ->
            Count = increment_test_counter(mixed_attempts_counter) - 1,
            case Count of
                0 -> {200, <<"OK">>};
                _ -> {400, <<"fail">>}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 100,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items1 = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items1, Opts),
        Items2 = [new_structured_data_item(2, 10, Opts)],
        submit_test_items(Items2, Opts),
        TXs = hb_mock_server:get_requests(tx, 5, ServerHandle),
        ?assert(length(TXs) >= 5, length(TXs)),
        ok
    after
        cleanup_test_counter(mixed_attempts_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

parallel_task_execution_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    SleepTime = 120,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        chunk => fun(_Req) ->
            timer:sleep(SleepTime),
            {200, <<"OK">>}
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"bundler-workers">> => 5
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        lists:foreach(
            fun(I) ->
                Items = [new_structured_data_item(I, 10, Opts)],
                submit_test_items(Items, Opts)
            end,
            lists:seq(1, 10)
        ),
        StartTime = erlang:system_time(millisecond),
        Chunks = hb_mock_server:get_requests(chunk, 10, ServerHandle),
        ElapsedTime = erlang:system_time(millisecond) - StartTime,
        ?assertEqual(10, length(Chunks)),
        ?assert(ElapsedTime < 2000, "ElapsedTime: " ++ integer_to_list(ElapsedTime)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

exponential_backoff_timing_test() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    FailCount = 5,
    setup_test_counter(backoff_cap_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        tx => fun(_Req) ->
            Timestamp = erlang:system_time(millisecond),
            Attempt = increment_test_counter(backoff_cap_counter),
            Count = Attempt - 1,
            add_test_attempt_timestamp(backoff_cap_counter, Attempt, Timestamp),
            case Count < FailCount of
                true -> {400, <<"fail">>};
                false -> {200, <<"OK">>}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 100,
            <<"retry-max-delay-ms">> => 500,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items, Opts),
        TXs = hb_mock_server:get_requests(tx, FailCount + 1, ServerHandle, 5000),
        ?assertEqual(FailCount + 1, length(TXs)),
        Timestamps = test_attempt_timestamps(backoff_cap_counter),
        ?assertEqual(6, length(Timestamps)),
        [T1, T2, T3, T4, T5, T6] = Timestamps,
        Delay1 = T2 - T1,
        Delay2 = T3 - T2,
        Delay3 = T4 - T3,
        Delay4 = T5 - T4,
        Delay5 = T6 - T5,
        ?assert(Delay1 >= 70 andalso Delay1 =< 200, Delay1),
        ?assert(Delay2 >= 150 andalso Delay2 =< 300, Delay2),
        ?assert(Delay3 >= 300 andalso Delay3 =< 500, Delay3),
        ?assert(Delay4 >= 400 andalso Delay4 =< 700, Delay4),
        ?assert(Delay5 >= 400 andalso Delay5 =< 700, Delay5),
        ok
    after
        cleanup_test_counter(backoff_cap_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

independent_task_retry_counts_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    setup_test_counter(independent_retry_counter),
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)},
        tx => fun(_Req) ->
            Count = increment_test_counter(independent_retry_counter) - 1,
            case Count < 2 of
                true -> {400, <<"fail">>};
                false -> {200, <<"OK">>}
            end
        end
    }),
    try
        Opts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1,
            <<"retry-base-delay-ms">> => 100,
            <<"retry-jitter">> => 0
        },
        hb_http_server:start_node(Opts),
        ensure_server(Opts),
        Items1 = [new_structured_data_item(1, 10, Opts)],
        submit_test_items(Items1, Opts),
        hb_mock_server:get_requests(tx, 3, ServerHandle),
        Items2 = [new_structured_data_item(2, 10, Opts)],
        submit_test_items(Items2, Opts),
        TotalAttempts = 4,
        TXs = hb_mock_server:get_requests(tx, TotalAttempts, ServerHandle),
        ?assertEqual(TotalAttempts, length(TXs)),
        ok
    after
        cleanup_test_counter(independent_retry_counter),
        stop_test_servers(ServerHandle, NodeOpts)
    end.

invalid_item_test_parallel() ->
    Anchor = rand:bytes(32),
    Price = 12345,
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(#{
        price => {200, integer_to_binary(Price)},
        tx_anchor => {200, hb_util:encode(Anchor)}
    }),
    try
        ClientOpts = #{},
        TestOpts = NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        },
        Node = hb_http_server:start_node(TestOpts#{
            <<"debug-print">> => false
        }),
        % Create a valid signed item
        Item = ar_bundles:sign_item(
            #tx{
                data = <<"testdata">>,
                tags = [{<<"tag1">>, <<"value1">>}]
            },
            ar_wallet:new()
        ),
        % Tamper with the data after signing (this invalidates the signature)
        TamperedItem = Item#tx{data = <<"tampereddata">>},
        StructuredItem = hb_message:convert(
            TamperedItem, <<"structured@1.0">>, <<"ans104@1.0">>, TestOpts),
        % The node refuses the item when it arrives: its commitment does not
        % verify.
        PostResult = post_data_item(Node, TamperedItem, ClientOpts),
        ?assertMatch({error, #{ <<"status">> := 400 }}, PostResult),
        DirectResult = dev_bundler:item(#{}, StructuredItem, TestOpts),
        ?assertMatch({error, #{
            <<"status">> := 400,
            <<"error">> := <<"invalid-item">>,
            <<"details">> := <<"signature-verification-failed">>}}, DirectResult),
        % An item with two ANS-104 commitments cannot be sized for its bundle
        % format: the node refuses it, and it must not be in the item index.
        Signed1 =
            hb_message:commit(
                hb_message:uncommitted(StructuredItem),
                #{ <<"priv-wallet">> => hb:wallet() },
                #{ <<"commitment-device">> => <<"ans104@1.0">> }
            ),
        Signed2 =
            hb_message:commit(
                hb_message:uncommitted(Signed1),
                #{ <<"priv-wallet">> => hb:wallet() },
                #{ <<"commitment-device">> => <<"ans104@1.0">> }
            ),
        Unsigned1 = hb_message:uncommitted(Signed1),
        TwoSigned =
            Unsigned1#{
                <<"commitments">> =>
                    hb_maps:merge(
                        hb_maps:get(<<"commitments">>, Signed1),
                        hb_maps:get(<<"commitments">>, Signed2)
                    )
            },
        ?assertThrow(_, dev_bundler:item(#{}, TwoSigned, TestOpts)),
        ?assertEqual([], dev_bundler_cache:list_item_ids(TestOpts)),
        ok
    after
        stop_test_servers(ServerHandle, NodeOpts)
    end.

cache_write_failure_test_parallel() ->
    Wallet = ar_wallet:new(),
    GoodOpts = #{
        <<"priv-wallet">> => Wallet,
        <<"store">> => hb_test_utils:test_store()
    },
    BadOpts = #{
        <<"priv-wallet">> => Wallet,
        <<"store">> => undefined,
        <<"debug-print">> => false,
        <<"bundler-accept">> => <<"anyone">>
    }, % Invalid store will cause cache write to fail
    % Start bundler with a valid store so recovery/init paths succeed.
    ensure_server(GoodOpts),
    Item = ar_bundles:sign_item(
        #tx{
            data = <<"testdata">>,
            tags = [{<<"tag1">>, <<"value1">>}]
        },
        ar_wallet:new()
    ),
    StructuredItem = hb_message:convert(
        Item, <<"structured@1.0">>, <<"ans104@1.0">>, GoodOpts),
    % Call item/3 directly without a store, should cause cache write
    % to fail.
    Result = dev_bundler:item(#{}, StructuredItem, BadOpts),
    ?assertMatch({error, #{
        <<"status">> := 500,
        <<"error">> := <<"cache-write-failed">>}}, Result),
    ok.

stop_test_servers(ServerHandle) ->
    stop_test_servers(ServerHandle, #{}).
stop_test_servers(ServerHandle, _Opts) ->
    hb_mock_server:stop(ServerHandle).

test_bundle(Opts) ->
    Anchor = rand:bytes(32),
    Price = 12345,
    % NodeOpts redirects arweave gateway requests to the mock server.
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(
        #{
            price => {200, integer_to_binary(Price)},
            tx_anchor => {200, hb_util:encode(Anchor)}
        }
    ),
    try
        ClientOpts = #{},
        NodeOpts2 = maps:merge(NodeOpts, Opts),
        Node = hb_http_server:start_node(NodeOpts2#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store()
        }),
        %% Upload 3 data items across 4 chunks.
        Item1 = new_data_item(1, floor(2.5 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item1, ClientOpts)),
        Item2 = new_data_item(2, ?DATA_CHUNK_SIZE),
        ?assertMatch({ok, _}, post_data_item(Node, Item2, ClientOpts)),
        Item3 = new_data_item(3, floor(0.25 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item3, ClientOpts)),
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle),
        ?assertEqual(1, length(TXs)),
        %% Wait for expected chunks
        Proofs = hb_mock_server:get_requests(chunk, 4, ServerHandle),
        ?assertEqual(4, length(Proofs)),
        assert_bundle(
            Node,
            [Item1, Item2, Item3], Anchor, Price, hd(TXs), Proofs, ClientOpts),
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

test_api_error(Responses) ->
    {ServerHandle, NodeOpts} = hb_mock_server:start_arweave_gateway(Responses),
    try
        ClientOpts = #{},
        Node = hb_http_server:start_node(NodeOpts#{
            <<"priv-wallet">> => ar_wallet:new(),
            <<"store">> => hb_test_utils:test_store(),
            <<"bundler-max-items">> => 1
        }),
        Item1 = new_data_item(1, floor(2.5 * ?DATA_CHUNK_SIZE)),
        ?assertMatch({ok, _}, post_data_item(Node, Item1, ClientOpts)),
        % Since there was an error either before or while posting the tx,
        % no bundles should be posted and no chunks should be posted.
        TXs = hb_mock_server:get_requests(tx, 1, ServerHandle, 200),
        ?assertEqual([], TXs),
        Chunks = hb_mock_server:get_requests(chunk, 1, ServerHandle, 200),
        ?assertEqual([], Chunks),
        % Now that we dispatch asynchronously, an error won't cause the
        % Item to remain in the queue. Instead we'll rely on the retry
        % logic to pick it up.
        ok
    after
        %% Always cleanup, even if test fails
        stop_test_servers(ServerHandle, NodeOpts)
    end.

new_data_item(Index, Size) ->
    new_data_item(Index, Size, ar_wallet:new()).

new_structured_data_item(Index, Size, Opts) ->
    hb_message:convert(
        new_data_item(Index, Size),
        <<"structured@1.0">>,
        <<"ans104@1.0">>,
        Opts
    ).

submit_test_items([], _Opts) ->
    ok;
submit_test_items(Items, Opts) ->
    lists:foreach(
        fun(Item) ->
            ?assertMatch({ok, _}, item(#{}, Item, Opts))
        end,
        Items
    ).

new_data_item(Index, Size, Wallet) ->
    Data = rand:bytes(Size),
    Tag = <<"tag", (integer_to_binary(Index))/binary>>,
    Value = <<"value", (integer_to_binary(Index))/binary>>,
    ar_bundles:sign_item(
        #tx{
            data = Data,
            tags = [{Tag, Value}]
        },
        Wallet
    ).

post_data_item(Node, Item, Opts) ->
    StructuredItem = hb_message:convert(
        Item,
        <<"structured@1.0">>,
        <<"ans104@1.0">>,
        Opts
    ),
    post_structured_item(Node, StructuredItem, Opts).

%% @doc Post an already-`structured@1.0' message to the bundler endpoint.
post_structured_item(Node, StructuredItem, Opts) ->
    hb_http:post(
        Node,
        #{
            <<"path">> => <<"/~bundler@1.0/tx">>,
            <<"bundler-subject">> => <<"body">>,
            <<"body">> => StructuredItem
        },
        Opts
    ).

%% @doc Reconstitute a bundle transaction from a captured `tx' request and
%% its `chunk' proof requests: decode the header, validate every chunk's
%% merkle path, then concatenate the chunks in offset order to recover the
%% transaction data.
reconstitute_tx(TXRequest, Proofs) ->
    TXBinary = maps:get(<<"body">>, TXRequest),
    TXJSON = hb_json:decode(TXBinary),
    TXHeader = ar_tx:json_struct_to_tx(TXJSON),
    %% Decode all chunks with their offsets, sort by offset, then concatenate
    ChunksWithOffsets = lists:map(
        fun(ChunkRequest) ->
            ProofBinary = maps:get(<<"body">>, ChunkRequest),
            ProofJSON = hb_json:decode(ProofBinary),
            Offset = binary_to_integer(maps:get(<<"offset">>, ProofJSON)),
            Chunk = hb_util:decode(maps:get(<<"chunk">>, ProofJSON)),
            DataRoot = hb_util:decode(maps:get(<<"data_root">>, ProofJSON)),
            DataSize = binary_to_integer(maps:get(<<"data_size">>, ProofJSON)),
            DataPath = hb_util:decode(maps:get(<<"data_path">>, ProofJSON)),
            Valid = ar_merkle:validate_path(DataRoot, Offset, DataSize, DataPath),
            ?assertNotEqual(false, Valid),
            {ChunkID, StartOffset, EndOffset} = Valid,
            ?assertEqual(ChunkID, ar_tx:generate_chunk_id(Chunk)),
            ?assertEqual(EndOffset - StartOffset, byte_size(Chunk)),
            {Offset, Chunk}
        end,
        Proofs
    ),
    SortedChunks = lists:sort(fun({O1, _}, {O2, _}) -> O1 =< O2 end, ChunksWithOffsets),
    Chunks = [Chunk || {_Offset, Chunk} <- SortedChunks],
    TXHeader#tx{ data = iolist_to_binary(Chunks) }.

assert_bundle(Node, ExpectedItems, Anchor, Price, TXRequest, Proofs, ClientOpts) ->
    %% Reconstitute the transaction with its data from the POSTed payloads.
    TX = reconstitute_tx(TXRequest, Proofs),
    ?event(debug_test, {tx, TX}),
    ?assert(ar_tx:verify(TX)),
    ?assertEqual(Anchor, TX#tx.anchor),
    ?assertEqual(Price, TX#tx.reward),
    TXStructured = hb_message:convert(
        TX, <<"structured@1.0">>, <<"tx@1.0">>, ClientOpts),
    ?event(debug_test, {tx_structured, TXStructured}),
    ?assert(hb_message:verify(TXStructured, all, ClientOpts)),
    %% Verify individual data items in the bundle
    BundleDeserialized = ar_bundles:deserialize(TX),
    ?event(debug_test, {bundle_deserialized, BundleDeserialized}),
    ?assertEqual(length(ExpectedItems), maps:size(BundleDeserialized#tx.data)),
    %% Verify each data item's signature and match with expected items
    lists:foreach(
        fun({Index, ExpectedItem}) ->
            Key = integer_to_binary(Index),
            BundledItem = maps:get(Key, BundleDeserialized#tx.data),
            ?assert(ar_bundles:verify_item(BundledItem)),
            ?assertEqual(ExpectedItem, BundledItem)
        end,
        lists:zip(lists:seq(1, length(ExpectedItems)), ExpectedItems)
    ),
    ?assertEqual(undefined, TX#tx.manifest),
    ?assertEqual(undefined, BundleDeserialized#tx.manifest),
    % Verify that the TX was cached
    SignedTXID = hb_message:id(TXStructured, signed, ClientOpts),
    CachedTXFromSignedID = read_from_cache(Node, SignedTXID),
    ?assert(hb_message:verify(CachedTXFromSignedID, all, ClientOpts)),
    UnsignedTXID = hb_message:id(TXStructured, unsigned, ClientOpts),
    CachedTXFromUnsignedID = read_from_cache(Node, UnsignedTXID),
    ?assert(hb_message:verify(CachedTXFromUnsignedID, all, ClientOpts)),
    % Verify that the items were cached
    lists:foreach(
        fun(Item) ->
            ItemStructured = hb_message:convert(
                Item, <<"structured@1.0">>, <<"ans104@1.0">>, ClientOpts),
            SignedItemID = hb_message:id(ItemStructured, signed, ClientOpts),
            CachedItemFromSignedID = read_from_cache(Node, SignedItemID),
            ?assert(hb_message:verify(CachedItemFromSignedID, all, ClientOpts)),
            UnsignedItemID = hb_message:id(ItemStructured, unsigned, ClientOpts),
            CachedItemFromUnsignedID = read_from_cache(Node, UnsignedItemID),
            ?assert(hb_message:verify(CachedItemFromUnsignedID, all, ClientOpts))
        end, ExpectedItems),
    ok.

read_from_cache(Node, Path) ->
    ReadMsg = #{
        <<"path">> => <<"/~cache@1.0/read">>,
        <<"method">> => <<"GET">>,
        <<"read">> => Path
    },
    case hb_http:get(Node, ReadMsg, #{}) of
        ReadResponse when is_binary(ReadResponse) -> ReadResponse;
        {ok, ReadResponse} -> ReadResponse;
        {error, Reason} -> {error, Reason}
    end.

setup_test_counter(Table) ->
    cleanup_test_counter(Table),
    ets:new(Table, [named_table, public, set]),
    ok.

cleanup_test_counter(Table) ->
    case ets:info(Table) of
        undefined -> ok;
        _ -> ets:delete(Table), ok
    end.

increment_test_counter(Table) ->
    ets:update_counter(Table, Table, {2, 1}, {Table, 0}).

get_test_counter(Table) ->
    case ets:lookup(Table, Table) of
        [{_, Value}] -> Value;
        [] -> 0
    end.

add_test_attempt_timestamp(Table, Attempt, Timestamp) ->
    ets:insert(Table, {{Table, Attempt}, Timestamp}).

test_attempt_timestamps(Table) ->
    TimestampEntries = [
        {Attempt, Timestamp}
        || {{Prefix1, Attempt}, Timestamp} <- ets:tab2list(Table),
            Prefix1 =:= Table
    ],
    [Timestamp || {_, Timestamp} <- lists:sort(TimestampEntries)].
