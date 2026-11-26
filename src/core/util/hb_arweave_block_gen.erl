%%% @doc Node-global write-generation counter for the Arweave block-height
%%% cache: bumped when a height is cached and read to detect new blocks without
%%% rescanning. A plain (non-preloaded) module so the preloaded Arweave devices
%%% can call it by name; the counter lives in `counters' via `persistent_term',
%%% so a bump is lock-free and never triggers a global GC.
-module(hb_arweave_block_gen).
-export([generation/0, bump/0]).

%% @doc Persistent-term slot holding the shared counters reference.
-define(GENERATION_KEY, {?MODULE, block_write_generation}).

%% @doc The current block-cache write generation.
generation() ->
    counters:get(ref(), 1).

%% @doc Advance the generation after a block height is cached.
bump() ->
    counters:add(ref(), 1, 1).

%% @doc Resolve the shared counter, creating it on first use.
ref() ->
    case persistent_term:get(?GENERATION_KEY, undefined) of
        undefined ->
            Ref = counters:new(1, [write_concurrency]),
            persistent_term:put(?GENERATION_KEY, Ref),
            persistent_term:get(?GENERATION_KEY, Ref);
        Ref -> Ref
    end.
