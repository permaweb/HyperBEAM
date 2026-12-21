%%% @doc Ordered hints for locating a locally cached header by weave offset.
-module(lib_arweave_block_ranges).
-export([opts/1, index_key/2, remember/2, next/3]).

-define(RANGES, <<"~arweave@2.9/cached-block-ranges">>).

%% @doc Select the same store for headers, their aliases and range lookups.
opts(Opts) ->
    LocalStore = hb_opts:get(store, [], hb_store:scope(Opts, local)),
    Opts#{ <<"store">> => hb_opts:get(arweave_block_store, LocalStore, Opts) }.

%% @doc Preserve numeric order in a store's lexicographic child keys.
index_key(End, Height) ->
    iolist_to_binary(io_lib:format(
        "weave-size=~20..0B&height=~20..0B", [End, Height])).

%% @doc Store the end and height so a lookup reads the current header.
remember(Block, Opts) ->
    maybe
        true ?= hb_opts:get(arweave_memoize_block_heights, false, Opts),
        StoreOpts = opts(Opts),
        {ok, End} ?=
            hb_util:safe_int(hb_maps:get(<<"weave-size">>, Block, undefined, StoreOpts)),
        {ok, Height} ?=
            hb_util:safe_int(hb_maps:get(<<"height">>, Block, undefined, StoreOpts)),
        Key = index_key(End, Height),
        hb_store:write(#{ <<?RANGES/binary, "/", Key/binary>> => <<>> }, StoreOpts)
    end.

%% @doc Return an empty page when the store has no usable hint.
next(From, Height, Opts) ->
    maybe
        true ?= hb_opts:get(arweave_memoize_block_heights, false, Opts),
        Req = #{ <<"list">> => ?RANGES, <<"from">> => index_key(From, Height),
            <<"limit">> => 1 },
        {ok, [Key]} ?= hb_store:list(Req, opts(Opts)),
        <<"weave-size=", End:20/binary, "&height=", H:20/binary>> ?= Key,
        {ok, BlockEnd} ?= hb_util:safe_int(End),
        {ok, BlockHeight} ?= hb_util:safe_int(H),
        true ?= {BlockEnd, BlockHeight} >= {From, Height},
        {ok, [#{ <<"weave-size">> => BlockEnd, <<"height">> => BlockHeight }]}
    else
        _ -> {ok, []}
    end.
