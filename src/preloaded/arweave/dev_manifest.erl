%%% @doc An Arweave path manifest resolution device. Follows the v1 schema:
%%% https://specs.ar.io/?tx=lXLd0OPwo-dJLB_Amz5jgIeDhiOkjXuM3-r0H_aiNj0
-module(dev_manifest).
-export([index/3, device_info/0, request/3]).
-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

%% @doc Use the `route/4' function as the handler for all requests, aside
%% from `keys' and `set', which are handled by the default resolver.
device_info() ->
    #{
        default => fun route/4,
        excludes => [keys, set, committers]
    }.

%% @doc Return the fallback index page when the manifest itself is requested.
-spec index(
    #{ index => #{ path => binary(), _ => _ }, paths => #{ _ => _ }, _ => _ },
    #{ _ => _ },
    #{ _ => _ }
) -> {ok, _} | {error, not_found}.
index(M1, M2, Opts) ->
    ?event(debug_manifest, {index_request, {base, M1}, {request, M2}}, Opts),
    case route(<<"index">>, M1, M2, Opts) of
        {ok, Index} ->
            ?event({manifest_index_returned, Index}),
            {ok, Index};
        {error, not_found} ->
            {error, not_found}
    end.

%% @doc Route a request to the associated data via its manifest.
-spec route(
    binary(),
    #{ paths => #{ _ => _ }, index => #{ path => binary(), _ => _ }, _ => _ },
    #{ _ => _ },
    #{ _ => _ }
) -> {ok, _} | {error, not_found}.
route(<<"index">>, M1, M2, Opts) ->
    ?event({manifest_index, M1, M2}),
    case manifest(M1, <<>>, Opts) of
        {ok, Manifest} ->
            % Get the path to the index page from the manifest. We make
            % sure to use `hb_maps:get/4' to ensure that we do not recurse
            % on the `index' key with an `ao' resolve.
            Index =
                hb_maps:get(
                    <<"index">>,
                    Manifest,
                    #{},
                    Opts
                ),
            ?event(debug_manifest,
                {manifest_index_found,
                    {index, Index},
                    {manifest, Manifest}
                }
            ),
            Path = hb_maps:get(<<"path">>, Index, not_found, Opts),
            case Path of
                not_found ->
                    ?event({manifest_path_not_found, <<"index/path">>}),
                    {error, not_found};
                % No manifest path can be named `index': this clause owns that key.
                <<"index">> ->
                    ?event({manifest_path_not_found, <<"index/path">>}),
                    {error, not_found};
                _ ->
                    ?event({manifest_path, Path}),
                    route(Path, M1, M2, Opts#{ <<"manifest-404">> => error })
            end;
        {error, not_found} ->
            ?event(manifest_not_parsed),
            {error, not_found}
    end;
route(Key, M1, M2, Opts) ->
    ?event(debug_manifest, {manifest_lookup, {key, Key}, {m1, M1}, {m2, {explicit, M2}}}),
    case find_path(Key, M1, Opts) of
        no_path_match when ?IS_ID(Key) ->
            ?event({manifest_reading_id, Key}),
            hb_cache:read(Key, Opts);
        no_path_match ->
            % Support materialized view in some JavaScript frameworks.
            case hb_opts:get(manifest_404, fallback, Opts) of
                error ->
                    ?event({manifest_404_error, {key, Key}}),
                    {error, not_found};
                fallback ->
                    ?event({manifest_fallback, {key, Key}}),
                    route(<<"index">>, M1, M2, Opts)
            end;
        Result ->
            ?event({manifest_lookup_success, {key, Key}, {result, Result}}),
            try {ok, hb_cache:ensure_loaded(Result, Opts)}
            catch _:_:_ -> {error, not_found}
            end
    end.

%% @doc Find a path in either a flat or already-nested manifest map.
find_path(Key, Base, Opts) ->
    Root = hb_path:hd(#{ <<"path">> => Key }, Opts),
    case find_path(Key, Key, Base, Opts) of
        no_path_match when Root =/= Key -> find_path(Key, Root, Base, Opts);
        Result -> Result
    end.

%% @doc Parse the relevant manifest subtree and find the requested path.
find_path(Key, Filter, Base, Opts) ->
    {ok, Manifest} = manifest(Base, Filter, Opts),
    {ok, Paths} = maps:find(<<"paths">>, Manifest),
    find_path(hb_path:term_to_path_parts(Key, Opts), Paths).

%% @doc Traverse a decoded manifest map without loading its leaf link.
find_path([Key], Paths) ->
    maps:get(Key, Paths, no_path_match);
find_path([Key | Rest], Paths) ->
    case maps:get(Key, Paths, no_path_match) of
        Nested when is_map(Nested) -> find_path(Rest, Nested);
        _ -> no_path_match
    end.

%% @doc Implement the `on/request' hook for the `manifest@1.0' device, finding
%% requests for legacy (non-device-tagged) manifests and casting them to
%% `manifest@1.0' before execution. Allowing `/ID/path` style access for old data.
%% A request with the `manifest-skip' key is returned as it is, so `/ID' of a
%% manifest gives the manifest message.
-spec request(#{ _ => _ }, #{ body := [_], _ => _ }, #{ _ => _ }) ->
    {ok, #{ body := [_], _ => _ }}
    | {error, #{ status := integer(), body := binary() }}.
request(Base, Req, Opts) ->
    ?event({on_req_manifest_detector, {base, Base}, {req, Req}}),
    maybe
        false ?=
            hb_maps:is_key(
                <<"manifest-skip">>,
                hb_maps:get(<<"request">>, Req, #{}, Opts),
                Opts
            ),
        {ok, [PrimaryMsg|Rest]} ?= hb_maps:find(<<"body">>, Req, Opts),
        {ok, Loaded} ?= load(PrimaryMsg, Opts),
        ?event(debug_manifest, {loaded, Loaded}),
        % Must handle three cases:
        % 1. The maybe_cast is not a manifest, so we return the *loaded* request,
        %    such that the work to load it is not wasted.
        % 2. The maybe_cast is a manifest, and there are no other elements of
        %    the path, so we add the `index' path and return.
        % 3. The maybe_cast is a manifest, and there are other elements of
        %    the path, so we resolve their combined key against the manifest.
        case {Rest, maybe_cast_manifest(Loaded, Opts)} of
            {_, ignored} ->
                ?event(
                    debug_manifest,
                    {non_manifest_returning_loaded, {loaded, Loaded}, {rest, Rest}}),
                {ok, Req#{ <<"body">> => [Loaded|Rest] }};
            {[], {ok, Casted}} ->
                ?event(debug_manifest, {manifest_returning_index, {req, Req}}),
                {ok, Req#{ <<"body">> => [Casted, #{<<"path">> => <<"index">>}] }};
            {_, {ok, _}} ->
                Key = compact(Rest, Opts),
                ?event(debug_manifest,
                    {manifest_returning_subpath, {req, Req}, {key, Key}}),
                case route(Key, Loaded, Req, Opts) of
                    {ok, Result} ->
                        {ok, Req#{ <<"body">> => [Result] }};
                    {error, not_found} ->
                        {error, not_found}
                end
        end
    else
        {error, not_found} ->
            ?event(debug_manifest, {not_found_on_load, {req, Req}}),
            {
                error,
                #{
                    <<"status">> => 404,
                    <<"body">> => <<"Not Found">>
                }
            };
        Error ->
            ?event_debug(debug_manifest, {request_ignored, {unexpected, Error}}),
            % On other errors, we return the original request.
            {ok, Req}
    end.

%% @doc Collapse the path fields in a request sequence into one manifest key.
compact(Requests, Opts) ->
    hb_path:to_binary(
        [
            case Req of
                Map when is_map(Map) -> hb_maps:get(<<"path">>, Map, <<>>, Opts);
                Path -> Path
            end
         || Req <- Requests
        ]
    ).

%% @doc Cast a message to `manifest@1.0` if it has the correct content-type but
%% no other device is specified.
load(Msg, _Opts) when is_map(Msg) -> {ok, Msg};
load(List, _Opts) when is_list(List) -> skip;
load({as, _, _}, _Opts) -> skip;
load({resolve, _}, _Opts) -> skip;
load(ID, Opts) when ?IS_ID(ID) ->
    case hb_cache:read(ID, Opts) of
        {ok, Msg} -> load(Msg, Opts);
        _ ->
            ?event(debug_maybe_cast_manifest, {message_load_failed, {id, ID}}),
            {error, not_found}
    end;
load(URI, Opts) when is_binary(URI) ->
    case hb_uri:maybe_from(URI, Opts) of
        {ok, Msg} when is_map(Msg) -> {ok, Msg};
        {ok, _} -> skip;
        {error, not_found} ->
            ?event(debug_maybe_cast_manifest, {message_load_failed, {uri, URI}}),
            {error, not_found};
        Error -> Error
    end;
load(Msg, Opts) when ?IS_LINK(Msg) ->
    try load(hb_cache:ensure_loaded(Msg, Opts), Opts)
    catch
        _ ->
            ?event(debug_maybe_cast_manifest, {message_load_failed, {link, Msg}}),
            {error, not_found}
    end.

maybe_cast_manifest(Msg, Opts) ->
    case hb_maps:find(<<"device">>, Msg, Opts) of
        {ok, X} when X == <<"manifest@1.0">> -> {ok, Msg};
        _ ->
            case hb_maps:find(<<"content-type">>, Msg, Opts) of
                {ok, <<"application/x.arweave-manifest", _/binary>>} ->
                    ?event(debug_maybe_cast_manifest, {manifest_casting, {msg, Msg}}),
                    {ok, {as, <<"manifest@1.0">>, Msg}};
                _IgnoredContentType ->
                    ignored
            end
    end.

%% @doc Find and deserialize a manifest from the given base, returning a 
%% message with the `~manifest@1.0' device.
manifest(Base, Path, Opts) ->
    JSON =
        hb_maps:get_first(
            [
                {Base, <<"data">>},
                {Base, <<"body">>}
            ],
            not_found,
            Opts
    ),
    StructuredManifest = #{ <<"paths">> := StructuredPaths } =
        decode_manifest(JSON, Path, Opts),
    LinkifiedPaths = linkify(StructuredPaths, Opts),
    Structured = StructuredManifest#{ <<"paths">> => LinkifiedPaths },
    {ok, Structured#{ <<"device">> => <<"manifest@1.0">> }}.

%% @doc Decode a manifest while retaining only paths relevant to the current
%% route component.
decode_manifest(JSON, Path, Opts) ->
    Prefix = <<Path/binary, "/">>,
    PrefixSize = byte_size(Prefix),
    {Manifest, _, <<>>} =
        json:decode(
            JSON,
            {0, #{}},
            #{
                object_start =>
                    fun({Depth, _}) -> {Depth + 1, #{}} end,
                object_push =>
                    fun
                        (Key, Value, {2, Object}) ->
                            {2,
                                case Key of
                                    K when K =:= <<"path">>; K =:= Path ->
                                        hb_util:deep_set(Key, Value, Object, Opts);
                                    <<Prefix:PrefixSize/binary, _/binary>> ->
                                        hb_util:deep_set(Key, Value, Object, Opts);
                                    _ ->
                                        Object
                                end
                            };
                        (Key, Value, {Depth, Object}) ->
                            {Depth, Object#{ Key => Value }}
                    end,
                object_finish =>
                    fun({_, Object}, Parent) -> {Object, Parent} end
            }
        ),
    Manifest.

%% @doc Generate a nested message of links to content from a parsed (and
%% structured) manifest.
linkify(#{ <<"id">> := ID }, Opts) when is_binary(ID) ->
    LinkOptsBase = (maps:with([<<"store">>], Opts))#{ <<"scope">> => [local, remote]},
    {link, <<"ao:", ID/binary>>, LinkOptsBase};
linkify(Manifest, Opts) when is_map(Manifest) ->
    hb_maps:map(
        fun(_Key, Val) -> linkify(Val, Opts) end,
        Manifest,
        Opts
    );
linkify(Manifest, Opts) when is_list(Manifest) ->
    lists:map(
        fun(Item) -> linkify(Item, Opts) end,
        Manifest
    );
linkify(Manifest, _Opts) ->
    Manifest.

%%% Tests

resolve_test_parallel() ->
    Opts = #{
        <<"store">> => hb_opts:get(store, no_viable_store, #{}),
        <<"on">> => #{
            <<"request">> => #{
                <<"device">> => <<"manifest@1.0">>
            }
        }
    },
    IndexPage = #{
        <<"content-type">> => <<"text/html">>,
        <<"body">> => <<"Page 1">>
    },
    {ok, IndexID} = hb_cache:write(IndexPage, Opts),
    Page2 = #{
        <<"content-type">> => <<"text/html">>,
        <<"body">> => <<"Page 2">>
    },
    {ok, Page2ID} = hb_cache:write(Page2, Opts),
    Manifest = #{
        <<"paths">> => #{
            <<"nested">> => #{ <<"page2">> => #{ <<"id">> => Page2ID } },
            <<"page1">> => #{ <<"id">> => IndexID }
        },
        <<"index">> => #{ <<"path">> => <<"page1">> }
    },
    JSON = hb_json:encode(Manifest),
    ManifestMsg =
        #{
            <<"device">> => <<"manifest@1.0">>,
            <<"body">> => JSON
        },
    LegacyManifestWithCT =
        #{
            <<"content-type">> => <<"application/x.arweave-manifest+json">>,
            <<"body">> => JSON
        },
    {ok, ManifestID} = hb_cache:write(ManifestMsg, Opts),
    {ok, LegacyManifestID} = hb_cache:write(LegacyManifestWithCT, Opts),
    ?event({manifest_id, ManifestID}),
    Node = hb_http_server:start_node(Opts),
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 1">> }},
        hb_http:get(Node, << ManifestID/binary, "/index" >>, Opts)
    ),
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 2">>}}, 
        hb_http:get(Node, << ManifestID/binary, "/nested/page2" >>, Opts)),
    % Making the same requests to a node with the `request' hook enabled should
    % yield the same results.
    ?event({legacy_manifest_id, LegacyManifestID}),
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 1">> }},
        hb_http:get(Node, << LegacyManifestID/binary, "/index" >>, Opts)
    ),
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 2">>}}, 
        hb_http:get(Node, << LegacyManifestID/binary, "/nested/page2" >>, Opts)),
    % A legacy manifest given by an `ao:' URI is cast in the same way.
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 1">> }},
        hb_http:get(Node, << "/ao:", LegacyManifestID/binary, "/index" >>, Opts)
    ),
    % A request with the `manifest-skip' key gets the manifest message.
    ?assertMatch(
        {ok, #{ <<"body">> := JSON }},
        hb_http:get(Node, << ManifestID/binary, "?manifest-skip" >>, Opts)
    ),
    ok.

manifest_default_fallback_test_parallel() ->
    Opts = #{ <<"store">> => hb_opts:get(store, no_viable_store, #{}) },
    {ok, ManifestID} = create_generic_manifest(Opts),
    ?event({manifest_id, ManifestID}),
    Node = hb_http_server:start_node(Opts),
    ?assertMatch(
        {ok, #{ <<"body">> := <<"Page 1">> }},
        hb_http:get(Node, << ManifestID/binary, "/invalid_path" >>, Opts)
    ),
    % A manifest whose index path is missing is not found: no second fallback.
    {ok, DanglingID} =
        hb_cache:write(
            #{
                <<"device">> => <<"manifest@1.0">>,
                <<"body">> =>
                    hb_json:encode(#{
                        <<"index">> => #{ <<"path">> => <<"gone">> },
                        <<"paths">> => #{}
                    })
            },
            Opts
        ),
    Self = self(),
    spawn(fun() ->
        Self ! {res, hb_http:get(Node, << DanglingID/binary, "/invalid_path" >>, Opts)}
    end),
    ?assertMatch(
        {error, not_found},
        receive {res, R} -> R after 5000 -> timeout end
    ),
    ok.

manifest_404_error_test_parallel() ->
    Opts = #{
        <<"store">> => hb_opts:get(store, no_viable_store, #{}),
        <<"manifest-404">> => error
    },
    {ok, ManifestID} = create_generic_manifest(Opts),
    ?event({manifest_id, ManifestID}),
    Node = hb_http_server:start_node(Opts),
    ?assertMatch(
        {error, not_found},
        hb_http:get(Node, << ManifestID/binary, "/invalid_path" >>, Opts)
    ),
    ok.

create_generic_manifest(Opts) ->
    IndexPage = #{
        <<"content-type">> => <<"text/html">>,
        <<"body">> => <<"Page 1">>
    },
    {ok, IndexID} = hb_cache:write(IndexPage, Opts),
    Manifest = #{
        <<"paths">> => #{
            <<"page1">> => #{ <<"id">> => IndexID }
        },
        <<"index">> => #{ <<"path">> => <<"page1">> }
    },
    JSON = hb_json:encode(Manifest),
    ManifestMsg =
        #{
            <<"device">> => <<"manifest@1.0">>,
            <<"body">> => JSON
        },
    hb_cache:write(ManifestMsg, Opts).

%% @doc Download the manifest raw data. 
%% NOTE: This test requests data to arweave node
manifest_download_via_raw_endpoint_test_ignore() ->
    Opts = #{
        <<"arweave-index-ids">> => true,
        <<"store">> => [
        #{
            <<"store-module">> => hb_store_arweave,
            <<"name">> => <<"arweave-store">>,
            <<"arweave-node">> => <<"https://arweave.net">>,
            <<"index-store">> => [hb_test_utils:test_store()]
        }
    ]},
    Node = hb_http_server:start_node(Opts),
    %% Force index the block that includes the manifest transaction
    _ = hb_http:get(
            Node,
            #{
                <<"path">> =>
                    <<"~copycat@1.0/arweave/?from+integer=1809222&to+integer=1809222"
                        "&reindex=true">>
            },
            #{}
        ),
    ?assertMatch(
        {ok,
            #{
                <<"arweave-id">> := <<"42jky7O3rzKkMOfHBXgK-304YjulzEYqHc9qyjT3efA">>,
                <<"content-length">> := 5868
            }
        },
        hb_http:get(
            Node,
            #{<<"path">> => <<"~arweave@2.9/raw=42jky7O3rzKkMOfHBXgK-304YjulzEYqHc9qyjT3efA">>},
            #{}
        )
    ).

%% @doc Accessing `/TXID` of a manifest transaction should access the index key.
manifest_inner_redirect_test_parallel() ->
    Opts = hb_name_test_utils:manifest_opts(),
    Node = hb_http_server:start_node(Opts),
    %% Request manifest to node.
    hb_test_utils:assert_manifest_response(
        Node,
        #{<<"path">> => <<"/42jky7O3rzKkMOfHBXgK-304YjulzEYqHc9qyjT3efA">>},
        <<"text/html">>,
        <<"<title>Portal</title>">>,
        Opts
    ).

%% @doc Accessing `/TXID/assets/ArticleBlock-Dtwjc54T.js` should return valid message.
access_key_path_in_manifest_test_parallel() ->
    Opts = hb_name_test_utils:manifest_opts(),
    Node = hb_http_server:start_node(Opts),
    hb_test_utils:assert_manifest_response(
        Node,
        #{<<"path">> => <<"/42jky7O3rzKkMOfHBXgK-304YjulzEYqHc9qyjT3efA/assets/ArticleBlock-Dtwjc54T.js">>},
        <<"application/javascript">>,
        <<"const __vite__mapDeps">>,
        Opts
    ).

%% This works with `not_found.js` but doesn't follow the logic if under a 
%% folder structure, like `assets/not_found.js .
manifest_should_fallback_on_not_found_path_test_parallel() ->
    Opts = hb_name_test_utils:manifest_opts(),
    Node = hb_http_server:start_node(Opts),
    hb_test_utils:assert_manifest_response(
        Node,
        #{<<"path">> => <<"/42jky7O3rzKkMOfHBXgK-304YjulzEYqHc9qyjT3efA/x.js">>},
        <<"text/html">>,
        <<"<title>Portal</title>">>,
        Opts
    ).

compact_test() ->
    Req = [#{<<"path">> => <<"guides">>}, #{<<"path">> => <<"http-api.html">>}],
    ?assertEqual(<<"guides/http-api.html">>, compact(Req, #{})),
    ?assertEqual(
       <<"guides/http-api.html">>, 
       compact([<<"guides">>, <<"http-api.html">>], #{})).

%% @doc Make sure we can load assets under a folder.
load_assets_under_a_folder_test_parallel() ->
    % cookbook ARNS, VtlRjwcwJVBQOTU3nZFWrDLdM4l4ctZkHuDorLQBID4
    Opts = hb_name_test_utils:manifest_opts(),
    Node = hb_http_server:start_node(Opts),
    Subdomain = <<"k3mvddyhgasvaubzgu3z3ekwvqzn2m4jpbznmza64dukznabea7a">>,
    hb_test_utils:assert_manifest_response(
        Node,
        #{
          <<"host">> => <<Subdomain/binary, ".localhost">>,
          <<"path">> => <<"/es/references/http-api.html">>
        },
        <<"text/html">>,
        <<"Obtener por campo">>,
        Opts
    ).

%% @doc Resolve a manifest path before treating an ID-length key as an ID.
manifest_path_precedes_id_fallback_test_parallel() ->
    % cookbook ARNS, VtlRjwcwJVBQOTU3nZFWrDLdM4l4ctZkHuDorLQBID4
    Opts = hb_name_test_utils:manifest_opts(),
    Node = hb_http_server:start_node(Opts),
    Subdomain = <<"k3mvddyhgasvaubzgu3z3ekwvqzn2m4jpbznmza64dukznabea7a">>,
    hb_test_utils:assert_manifest_response(
        Node,
        #{
          <<"host">> =>
            <<Subdomain/binary, ".localhost">>,
          <<"path">> => <<"/assets/http-api.html-b54313af.js">>
        },
        <<"application/javascript">>,
        <<"Fetching Transaction Data">>,
        Opts
    ).
