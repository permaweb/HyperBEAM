%%% @doc Codec for managing transformations from `ar_bundles'-style Arweave TX
%%% records to and from TABMs.
-module(dev_ans104).
-specification("../../../specs/ans104@1.0.md").
-device_libraries([lib_arweave_common]).
-export([to/3, to_hint/3, from/3, commit/3, verify/3]).
-export([serialize/3, deserialize/3]).
-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(BASE_FIELDS, [<<"anchor">>, <<"target">>]).

%% @doc Serialize a message or TX to a binary.
-spec serialize(binary() | #tx{} | #{ _ => _ }, #{ _ => _ }, #{ _ => _ }) ->
    {ok, binary()}.
serialize(Msg, Req, Opts) when is_map(Msg) ->
    serialize(hb_message:convert(Msg, <<"ans104@1.0">>, Opts), Req, Opts);
serialize(TX, _Req, _Opts) when is_record(TX, tx) ->
    {ok, ar_bundles:serialize(TX)}.

%% @doc Deserialize a binary ans104 message to a TABM.
-spec deserialize(
    binary() | #tx{} | #{ body := binary(), _ => _ },
    #{ _ => _ },
    #{ _ => _ }
) -> {ok, binary() | #{ _ => _ }}.
deserialize(#{ <<"body">> := Binary }, Req, Opts) ->
    deserialize(Binary, Req, Opts);
deserialize(Binary, Req = #{ <<"exclude-data">> := true }, Opts)
        when is_binary(Binary) ->
    {ok, _HeaderSize, TX} = ar_bundles:deserialize_header(Binary),
    deserialize(TX#tx{ data = <<>>, data_size = 0 }, Req, Opts);
deserialize(Binary, Req, Opts) when is_binary(Binary) ->
    deserialize(ar_bundles:deserialize(Binary), Req, Opts);
deserialize(TX, Req, Opts) when is_record(TX, tx) ->
    from(TX, Req, Opts).

%% @doc Sign a message with the committer of the request, or give it an
%% unsigned commitment.
-spec commit(#{ _ => _ }, #{ type := binary(), _ => _ }, #{ _ => _ }) ->
    {ok, #{ _ => _ }}.
commit(Msg, Req = #{ <<"type">> := <<"unsigned">> }, Opts) ->
    commit(Msg, Req#{ <<"type">> => <<"unsigned-sha256">> }, Opts);
commit(Msg, Req = #{ <<"type">> := <<"signed">>,
        <<"committer">> := #{ <<"device">> := <<"mldsa@1.0">> } }, Opts) ->
    commit(Msg, Req#{ <<"type">> => ?MLDSA65_SIGN_TYPE }, Opts);
commit(Msg, Req = #{ <<"type">> := <<"signed">> }, Opts) ->
    commit(Msg, Req#{ <<"type">> => ?RSA_SIGN_TYPE }, Opts);
commit(Msg, Req = #{ <<"type">> := Type }, Opts)
        when Type =:= ?RSA_SIGN_TYPE
        orelse Type =:= ?EDDSA_SIGN_TYPE
        orelse Type =:= ?ETHEREUM_SIGN_TYPE
        orelse Type =:= ?MLDSA65_SIGN_TYPE ->
    % Convert the given message to an ANS-104 TX record, sign it, and convert
    % it back to a structured message.
    {ok, TX} = to(hb_private:reset(Msg), Req, Opts),
    sign_tx(Msg, TX, Req, Opts);
commit(Msg, #{ <<"type">> := <<"unsigned-sha256">> }, Opts) ->
    % Remove the commitments from the message, convert it to ANS-104, then back.
    % This forces the message to be normalized and the unsigned ID to be
    % recalculated.
    {
        ok,
        hb_message:convert(
            hb_maps:without([<<"commitments">>], Msg, Opts),
            <<"ans104@1.0">>,
            <<"structured@1.0">>,
            Opts
        )
    }.

%% @doc Sign `TX', the item of `Msg', with the committer of the request, and
%% add its commitment to those of `Msg'.
sign_tx(Msg, TX, Req, Opts) ->
    Signed =
        lib_arweave_common:sign(
            Msg,
            (ar_tx:normalize(TX))#tx{ format = ans104 },
            Req,
            Opts
        ),
    SignedStructured =
        hb_message:convert(
            Signed,
            <<"structured@1.0">>,
            <<"ans104@1.0">>,
            Opts
        ),
    {ok,
        lib_arweave_common:add_commitment(
            <<"ans104@1.0">>,
            Msg,
            SignedStructured,
            Opts
        )
    }.

%% @doc Verify an ANS-104 commitment. Encoding refuses a message that lacks a
%% key that its commitment lists, or that bundles such a message, by throwing
%% `missing_committed_key': the commitment does not verify.
-spec verify(#{ _ => _ }, #{ _ => _ }, #{ _ => _ }) -> {ok, boolean()}.
verify(Msg, Req, Opts) ->
    ?event({verify, {base, Msg}, {req, Req}}),
    OnlyWithCommitment = hb_private:reset(Msg),
    ?event({verify, {only_with_commitment, OnlyWithCommitment}}),
    try do_verify(OnlyWithCommitment, Req, Opts)
    catch
        throw:{missing_committed_key, Key} ->
            ?event({verify, {committed_key_missing, Key}}),
            {ok, false};
        throw:{invalid_field, Field, _} when Field =:= owner; Field =:= signature ->
            {ok, false}
    end.

%% @doc Verify an ANS-104 commitment against the item encoded from the message.
do_verify(OnlyWithCommitment, Req, Opts) ->
    {ok, TX} = to(OnlyWithCommitment, Req, Opts),
    ?event({verify, {encoded, TX}}),
    Res =
        item_verifies(TX, Req, OnlyWithCommitment) andalso
            lib_arweave_common:verify_identity(TX, OnlyWithCommitment, Opts) andalso
            lib_arweave_common:verify_original_tags(
                TX, OnlyWithCommitment, Opts) andalso
            lib_arweave_common:verify_committed_keys(
                ?BASE_FIELDS, TX, fun lib_arweave_common:fields/3,
                OnlyWithCommitment, Opts),
    {ok, Res}.

%% @doc An unsigned commitment verifies when the item's unsigned ID is the
%% ID of the commitment; a signed one when the item's signature verifies.
item_verifies(TX, #{ <<"type">> := <<"unsigned-sha256">> }, Msg) ->
    [ID] = maps:keys(maps:get(<<"commitments">>, Msg, #{})),
    hb_util:human_id(ar_bundles:id(TX, unsigned)) =:= hb_util:human_id(ID);
item_verifies(TX, _Req, _Msg) ->
    ar_bundles:verify_item(TX).

%% @doc Convert a #tx record into a message map recursively.
-spec from(binary() | #tx{}, #{ _ => _ }, #{ _ => _ }) ->
    {ok, binary() | #{ _ => _ }}.
from(Binary, _Req, _Opts) when is_binary(Binary) -> {ok, Binary};
from(TX, Req, Opts) when is_record(TX, tx) ->
    case TX#tx.tags of
        [{<<"ao-type">>, <<"binary">>}] -> {ok, TX#tx.data};
        _ -> do_from(TX, Req, Opts)
    end.
do_from(RawTX, Req, Opts) ->
    % Ensure the TX is fully deserialized.
    TX = ar_bundles:deserialize(ar_tx:normalize(RawTX)),
    ?event({from, {parsed_tx, TX}}),
    % Get the fields, tags, and data from the TX.
    Fields = lib_arweave_common:fields(TX, <<>>, Opts),
    Tags = lib_arweave_common:tags(TX, Opts),
    Data = lib_arweave_common:data(TX, Req, Tags, fun dev_ans104:from/3, Opts),
    ?event({from,
        {parsed_components, {fields, Fields}, {tags, Tags}, {data, Data}}}),
    % Calculate the committed keys on from the TX.
    Keys = lib_arweave_common:committed(
        ?BASE_FIELDS, TX, Fields, Tags, Data, Opts),
    ?event({from, {determined_committed_keys, Keys}}),
    % Create the base message from the fields, tags, and data, filtering to
    % include only the keys that are committed. Will throw if a key is missing.
    Base = lib_arweave_common:base(Keys, Fields, Tags, Data, Opts),
    ?event({from, {calculated_base_message, Base}}),
    % Add the commitments to the message if the TX has a signature.
    FieldCommitments = lib_arweave_common:fields(TX, ?FIELD_PREFIX, Opts),
    WithCommitments = lib_arweave_common:with_commitments(
        ?BASE_FIELDS, TX, <<"ans104@1.0">>, FieldCommitments,
        Tags, Base, Keys, Opts),
    ?event({from, {parsed_message, WithCommitments}}),
    {ok, WithCommitments}.

%% @doc Inspect a message's ans104 commitment and, if it carries an
%% explicit `bundle' field, mirror that value onto the request `Req'. Bundling
%% is turned off for a message with a nested message signed by another device.
%% The message is encoded over the keys that its commitment lists; a message
%% without one, over all of its keys, not those of the message it is in.
to_hint(Msg, Req, Opts) ->
    Hint =
        case lib_arweave_common:item_hint(<<"ans104@1.0">>, Msg, Req, Opts) of
            not_found -> {ok, maps:remove(<<"committed">>, Req)};
            Found -> Found
        end,
    lib_arweave_common:signed_children_hint(Msg, Hint, Opts).

%% @doc Internal helper to translate a message to its #tx record representation,
%% which can then be used by ar_bundles to serialize the message. We call the 
%% message's device in order to get the keys that we will be checkpointing. We 
%% do this recursively to handle nested messages. The base case is that we hit
%% a binary, which we return as is.
-spec to(
    binary() | #tx{} | #{ _ => _ },
    #{ bundle => boolean(), _ => _ },
    #{ _ => _ }
) -> {ok, binary() | #tx{}}.
to(Binary, _Req, _Opts) when is_binary(Binary) ->
    % ar_bundles cannot serialize just a simple binary or get an ID for it, so
    % we turn it into a TX record with a special tag, tx_to_message will
    % identify this tag and extract just the binary.
    {ok,
        #tx{
            tags = [{<<"ao-type">>, <<"binary">>}],
            data = Binary
        }
    };
to(TX, _Req, _Opts) when is_record(TX, tx) -> {ok, TX};
to(TABM, Req, Opts) when is_map(TABM) ->
    % Ensure that the TABM is fully loaded if the `bundle` key is set to true.
    ?event(ans104_to, {to, {inbound, TABM}, {req, Req}},
        #{debug_print_verify => false}),
    TX = lib_arweave_common:to(
        <<"ans104@1.0">>, TABM, Req,
        fun lib_arweave_common:fields_to_tx/4,
        fun lib_arweave_common:excluded_tags/3,
        Opts
    ),
    ?event(ans104_to, {to, {result, TX}},
        #{debug_print_verify => false}),
    {ok, TX};
to(Other, _Req, _Opts) ->
    throw({invalid_tx, Other}).

%%% ANS-104-specific testing cases.

normal_tags_test() ->
    Msg = #{
        <<"first-tag">> => <<"first-value">>,
        <<"second-tag">> => <<"second-value">>
    },
    {ok, Encoded} = to(Msg, #{}, #{}),
    ?event({encoded, Encoded}),
    {ok, Decoded} = from(Encoded, #{}, #{}),
    ?event({decoded, Decoded}),
    ?assert(hb_message:match(Msg, Decoded)).

from_maintains_tag_name_case_test() ->
    TX = #tx {
        tags = [
            {<<"Test-Tag">>, <<"test-value">>}
        ]
    },
    SignedTX = ar_bundles:sign_item(TX, hb:wallet()),
    ?event({signed_tx, SignedTX}),
    ?assert(ar_bundles:verify_item(SignedTX)),
    TABM = hb_util:ok(from(SignedTX, #{}, #{})),
    ?event({tabm, TABM}),
    ConvertedTX = hb_util:ok(to(TABM, #{}, #{})),
    ?event({converted_tx, ConvertedTX}),
    ?assert(ar_bundles:verify_item(ConvertedTX)),
    ?assertEqual(ConvertedTX, ar_tx:normalize(SignedTX)).

restore_tag_name_case_from_cache_test() ->
    Opts = #{ <<"store">> => hb_test_utils:test_store() },
    TX = #tx {
        tags = [
            {<<"Test-Tag">>, <<"test-value">>},
            {<<"test-tag-2">>, <<"test-value-2">>}
        ]
    },
    SignedTX = ar_bundles:sign_item(TX, ar_wallet:new()),
    SignedMsg =
        hb_message:convert(
            SignedTX,
            <<"structured@1.0">>,
            <<"ans104@1.0">>,
            Opts
        ),
    SignedID = hb_message:id(SignedMsg, all),
    ?event({signed_msg, SignedMsg}),
    OnlyCommitted = hb_message:with_only_committed(SignedMsg, Opts),
    ?event({only_committed, OnlyCommitted}),
    {ok, ID} = hb_cache:write(SignedMsg, Opts),
    ?event({id, ID}),
    {ok, ReadMsg} = hb_cache:read(SignedID, Opts),
    ?event({restored_msg, ReadMsg}),
    {ok, ReadTX} = to(ReadMsg, #{}, Opts),
    ?event({restored_tx, ReadTX}),
    ?assert(hb_message:match(ReadMsg, SignedMsg)),
    ?assert(ar_bundles:verify_item(ReadTX)).

%% @doc Read the ArBundles ML-DSA-65 fixture and sign through the AO codec.
ml_dsa_65_test() ->
    {ok, Wire} = file:read_file("test/arbundles.js/ans104-item-ml-dsa-65.bin"),
    {ok, Vector} = file:read_file("test/httpsig-ml-dsa-65.json"),
    #{ <<"private_key_seed_hex">> := Hex, <<"public_key_base64">> := Pub } =
        json:decode(Vector),
    Key = ar_wallet:new(mldsa65, binary:decode_hex(Hex), base64:decode(Pub)),
    Opts = #{ <<"store">> => hb_test_utils:test_store() },
    URI = hb_committer:uri(Key, Opts),
    Item = ar_bundles:deserialize(Wire),
    ?assertEqual(mldsa65, Item#tx.signature_type),
    ?assertEqual(maps:get(<<"owner">>, Key), Item#tx.owner),
    ?assertEqual(<<"uri-mldsa-",
        "2zkm4pg3mr5qupwq77poi3celqahmpxtldl4seo5adpebyswirna">>, URI),
    ?assertEqual(URI, ar_wallet:to_address(Item#tx.owner, mldsa65)),
    OwnerDigest = crypto:hash(sha256, Item#tx.owner),
    ?assertEqual(OwnerDigest, ar_bundles:signer(Item)),
    ?assertEqual(OwnerDigest, ar_tx:get_owner_address(Item)),
    ?assertEqual(<<"aqlbdI3D0ICyaRRsSeaG3mqKFaMnq3y8vxpAg6MK2-c">>,
        hb_util:encode(Item#tx.id)),
    Msg = hb_message:convert(Item, <<"structured@1.0">>, <<"ans104@1.0">>, Opts),
    Read = hb_message:convert(Msg, <<"ans104@1.0">>, Opts),
    ?assertEqual(Wire, ar_bundles:serialize(Read)),
    ?assertEqual([URI], hb_message:signers(Msg, Opts)),
    Supported = lists:member(mldsa65, crypto:supports(public_keys)),
    ?assertEqual(Supported, hb_message:verify(Msg, [URI], Opts)),
    ?assertNot(hb_message:verify(Msg#{ <<"app-name">> => <<"other">> }, [URI], Opts)),
    ?assertNot(ar_bundles:verify_item(Item#tx{owner = <<0:256>>})),
    ?assertNot(ar_bundles:verify_item(Item#tx{signature = <<0:512>>})),
    ?assertNot(ar_tx:verify_tx_id(Item#tx.id, Item#tx{format = 2})),
    ?assertError(unsupported_tx_signature_type, ar_tx:sign(#tx{format = 2}, Key)),
    case Supported of
        true ->
            Signed = hb_message:commit(#{ <<"body">> => <<"native item">> }, Opts,
                #{ <<"commitment-device">> => <<"ans104@1.0">>,
                    <<"type">> => ?MLDSA65_SIGN_TYPE, <<"committer">> => Key }),
            Written = hb_message:convert(Signed, <<"ans104@1.0">>, Opts),
            ?assertEqual(mldsa65, Written#tx.signature_type),
            Cold = ar_bundles:deserialize(ar_bundles:serialize(Written)),
            ?assert(ar_bundles:verify_item(Cold)),
            ?assert(hb_message:verify(Signed, [URI], Opts));
        false -> ok
    end.

%% @doc Ensure that a message does not verify when the values of its committed
%% keys differ from those of the signed item. The item's tags and fields are
%% restored from its commitment, so the signature alone does not cover them.
modified_committed_value_test() ->
    TX =
        ar_bundles:sign_item(
            #tx {
                target = crypto:strong_rand_bytes(32),
                tags = [{<<"Content-Type">>, <<"application/json">>}],
                data = <<"{}">>
            },
            ar_wallet:new()
        ),
    Msg = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({msg, Msg}),
    ?assert(hb_message:verify(Msg, all, #{})),
    ModifiedTag =
        Msg#{ <<"content-type">> => <<"application/json; charset=utf-8">> },
    ?assertNot(hb_message:verify(ModifiedTag, all, #{})),
    ModifiedField =
        Msg#{ <<"target">> => hb_util:encode(crypto:strong_rand_bytes(32)) },
    ?assertNot(hb_message:verify(ModifiedField, all, #{})),
    % A `signature' given as a list does not verify.
    [{ID, Commitment}] = maps:to_list(maps:get(<<"commitments">>, Msg)),
    ListSignature = binary_to_list(maps:get(<<"signature">>, Commitment)),
    ?assertNot(
        hb_message:verify(
            Msg#{
                <<"commitments">> =>
                    #{ ID => Commitment#{ <<"signature">> => ListSignature } }
            },
            all,
            #{}
        )
    ),
    % A `public-key' that is not the item's `owner' does not verify.
    #{ <<"owner">> := OtherOwner } = ar_wallet:new(),
    ?assertMatch(
        {ok, false},
        ?MODULE:verify(
            Msg#{
                <<"commitments">> =>
                    #{
                        ID => Commitment#{
                            <<"public-key">> => hb_util:encode(OtherOwner)
                        }
                    }
            },
            #{},
            #{}
        )
    ).

%% @doc Committing a message with 126 keys and a nested message throws
%% `too_many_keys': its item would have 129 tags, and ANS-104 allows 128.
bundle_tag_count_test() ->
    Msg =
        (maps:from_list(
            [
                {<<"key-", (integer_to_binary(N))/binary>>, <<"value">>}
            ||
                N <- lists:seq(1, 126)
            ]
        ))#{ <<"nested">> => #{ <<"a">> => <<"b">> } },
    ?assertThrow(
        {too_many_keys, _},
        hb_message:commit(
            Msg,
            #{ <<"priv-wallet">> => ar_wallet:new() },
            #{
                <<"commitment-device">> => <<"ans104@1.0">>,
                <<"bundle">> => true
            }
        )
    ).

unsigned_duplicated_tag_name_test() ->
    TX = ar_tx:normalize(#tx {
        tags = [
            {<<"Test-Tag">>, <<"test-value">>},
            {<<"test-tag">>, <<"test-value-2">>}
        ]
    }),
    Msg = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({msg, Msg}),
    TX2 = hb_message:convert(Msg, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?event({tx2, TX2}),
    ?assertEqual(TX, TX2).

signed_duplicated_tag_name_test() ->
    TX = ar_bundles:sign_item(#tx {
        tags = [
            {<<"Test-Tag">>, <<"test-value">>},
            {<<"test-tag">>, <<"test-value-2">>}
        ]
    }, ar_wallet:new()),
    Msg = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({msg, Msg}),
    TX2 = hb_message:convert(Msg, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?event({tx2, TX2}),
    ?assertEqual(TX, TX2),
    ?assert(ar_bundles:verify_item(TX2)).
    
simple_to_conversion_test() ->
    Msg = #{
        <<"first-tag">> => <<"first-value">>,
        <<"second-tag">> => <<"second-value">>
    },
    {ok, Encoded} = to(Msg, #{}, #{}),
    ?event({encoded, Encoded}),
    {ok, Decoded} = from(Encoded, #{}, #{}),
    ?event({decoded, Decoded}),
    ?assert(hb_message:match(Msg, hb_message:uncommitted(Decoded, #{}))).

% @doc Ensure that items with an explicitly defined target field lead to:
% 1. A target being set in the `target' field of the TX record on inbound.
% 2. The parsed message having a `target' field which is committed.
% 3. The target field being placed back into the record, rather than the `tags',
%    on re-encoding.
external_item_with_target_field_test() ->
    TX =
        ar_bundles:sign_item(
            #tx {
                target = crypto:strong_rand_bytes(32),
                anchor = crypto:strong_rand_bytes(32),
                tags = [
                    {<<"test-tag">>, <<"test-value">>},
                    {<<"test-tag-2">>, <<"test-value-2">>}
                ],
                data = <<"test-data">>
            },
            ar_wallet:new()
        ),
    EncodedTarget = hb_util:encode(TX#tx.target),
    EncodedAnchor = hb_util:encode(TX#tx.anchor),
    ?event({tx, TX}),
    Decoded = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({decoded, Decoded}),
    ?assertEqual(EncodedTarget, hb_maps:get(<<"target">>, Decoded, undefined, #{})),
    ?assertEqual(EncodedAnchor, hb_maps:get(<<"anchor">>, Decoded, undefined, #{})),
    {ok, OnlyCommitted} = hb_message:with_only_committed(Decoded, #{}),
    ?event({only_committed, OnlyCommitted}),
    ?assertEqual(EncodedTarget, hb_maps:get(<<"target">>, OnlyCommitted, undefined, #{})),
    ?assertEqual(EncodedAnchor, hb_maps:get(<<"anchor">>, OnlyCommitted, undefined, #{})),
    Encoded = hb_message:convert(OnlyCommitted, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?assertEqual(TX#tx.target, Encoded#tx.target),
    ?assertEqual(TX#tx.anchor, Encoded#tx.anchor),
    ?event({result, {initial, TX}, {result, Encoded}}),
    ?assertEqual(TX, Encoded).

% @doc Ensure that an item made from a message whose `target' and `anchor' are
% not IDs carries them as tags: its `target' and `anchor' fields stay empty.
generate_item_with_target_tag_test() ->
    Msg =
        #{
            <<"target">> => Target = <<"NON-ID-TARGET">>,
            <<"anchor">> => Anchor = <<"NON-ID-ANCHOR">>,
            <<"other-key">> => <<"other-value">>
        },
    {ok, TX} = to(Msg, #{}, #{}),
    ?event({encoded_tx, TX}),
    % The encoded item leaves its `target' field empty, setting a tag instead.
    ?assertEqual(?DEFAULT_TARGET, TX#tx.target),
    ?assertEqual(?DEFAULT_ANCHOR, TX#tx.anchor),
    Decoded = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({decoded, Decoded}),
    % The decoded message should have the `target' key set to the tag value.
    ?assertEqual(Target, hb_maps:get(<<"target">>, Decoded, undefined, #{})),
    ?assertEqual(Anchor, hb_maps:get(<<"anchor">>, Decoded, undefined, #{})),
    {ok, OnlyCommitted} = hb_message:with_only_committed(Decoded, #{}),
    ?event({only_committed, OnlyCommitted}),
    % The target key should have been committed.
    ?assertEqual(Target, hb_maps:get(<<"target">>, OnlyCommitted, undefined, #{})),
    ?assertEqual(Anchor, hb_maps:get(<<"anchor">>, OnlyCommitted, undefined, #{})),
    Encoded = hb_message:convert(OnlyCommitted, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?event({result, {initial, TX}, {result, Encoded}}),
    ?assertEqual(TX, Encoded),
    % A `target' that is a message is bundled into the item's data.
    Bundled =
        hb_message:commit(
            Msg#{ <<"target">> => #{ <<"k">> => <<"v">> } },
            #{ <<"priv-wallet">> => hb:wallet() },
            #{
                <<"commitment-device">> => <<"ans104@1.0">>,
                <<"bundle">> => true
            }
        ),
    ?assert(hb_message:verify(Bundled)).

generate_item_with_target_field_test() ->
    Msg =
        hb_message:commit(
            #{
                <<"target">> => Target = hb_util:encode(crypto:strong_rand_bytes(32)),
                <<"anchor">> => Anchor = hb_util:encode(crypto:strong_rand_bytes(32)),
                <<"other-key">> => <<"other-value">>
            },
            #{ <<"priv-wallet">> => hb:wallet() },
            <<"ans104@1.0">>
        ),
    {ok, TX} = to(Msg, #{}, #{}),
    ?event({encoded_tx, TX}),
    ?assertEqual(Target, hb_util:encode(TX#tx.target)),
    ?assertEqual(Anchor, hb_util:encode(TX#tx.anchor)),
    Decoded = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({decoded, Decoded}),
    ?assertEqual(Target, hb_maps:get(<<"target">>, Decoded, undefined, #{})),
    ?assertEqual(Anchor, hb_maps:get(<<"anchor">>, Decoded, undefined, #{})),
    {ok, OnlyCommitted} = hb_message:with_only_committed(Decoded, #{}),
    ?event({only_committed, OnlyCommitted}),
    ?assertEqual(Target, hb_maps:get(<<"target">>, OnlyCommitted, undefined, #{})),
    ?assertEqual(Anchor, hb_maps:get(<<"anchor">>, OnlyCommitted, undefined, #{})),
    Encoded = hb_message:convert(OnlyCommitted, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?event({result, {initial, TX}, {result, Encoded}}),
    ?assertEqual(TX, Encoded).

type_tag_test() ->
    TX =
        ar_bundles:sign_item(
            #tx {
                tags = [{<<"type">>, <<"test-value">>}]
            },
            ar_wallet:new()
        ),
    ?event({tx, TX}),
    Structured = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({structured, Structured}),
    TX2 = hb_message:convert(Structured, <<"ans104@1.0">>, <<"structured@1.0">>, #{}),
    ?event({after_conversion, TX2}),
    ?assertEqual(TX, TX2).

ao_data_key_test() ->
    Msg =
        hb_message:commit(
            #{
                <<"other-key">> => <<"Normal value">>,
                <<"body">> => <<"Body value">>
            },
            #{ <<"priv-wallet">> => hb:wallet() },
            <<"ans104@1.0">>
        ),
    ?event({msg, Msg}),
    Enc = hb_message:convert(Msg, <<"ans104@1.0">>, #{}),
    ?event({enc, Enc}),
    ?assertEqual(<<"Body value">>, Enc#tx.data),
    % Serializing the message gives the binary of its item.
    ?assertEqual(
        {ok, ar_bundles:serialize(Enc)},
        hb_ao:raw(<<"ans104@1.0">>, <<"serialize">>, Msg, #{}, #{})
    ),
    Dec = hb_message:convert(Enc, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?event({dec, Dec}),
    ?assert(hb_message:verify(Dec, all, #{})),
    % An item with a `body' tag and no data verifies once decoded.
    TagTX =
        ar_bundles:sign_item(
            #tx{ tags = [{<<"body">>, <<"Body value">>}] },
            hb:wallet()
        ),
    TagDec =
        hb_message:convert(TagTX, <<"structured@1.0">>, <<"ans104@1.0">>, #{}),
    ?assert(hb_message:verify(TagDec, all, #{})),
    % An unsigned item with a `body' tag and no data encodes to itself once
    % decoded.
    Unsigned = ar_bundles:new_item(<<>>, <<>>, TagTX#tx.tags, <<>>),
    UnsignedDec =
        hb_message:convert(
            Unsigned,
            <<"structured@1.0">>,
            <<"ans104@1.0">>,
            #{}
        ),
    ?assertEqual(
        Unsigned,
        hb_message:convert(UnsignedDec, <<"ans104@1.0">>, #{})
    ),
    % A message with its own `ao-data-key' verifies once committed.
    Own =
        hb_message:commit(
            #{
                <<"ao-data-key">> => <<"other-key">>,
                <<"other-key">> => <<"Normal value">>
            },
            #{ <<"priv-wallet">> => hb:wallet() },
            <<"ans104@1.0">>
        ),
    ?assert(hb_message:verify(Own, all, #{})).

reserved_key_test() ->
    Wallet = ar_wallet:new(),
    Items = [
        #tx{ tags = [{<<"ao-data-key">>, Key}], data = <<"marker">> }
    ||
        Key <- [<<"commitments">>, <<"priv">>, <<"target">>]
    ] ++ [
        #tx{ tags = [{<<"commitments">>, <<"marker">>}] },
        #tx{ data = #{ <<"commitments">> => <<"marker">> } }
    ],
    lists:foreach(
        fun(Item) ->
            ?assertThrow(
                {invalid_field, _, _},
                from(ar_bundles:sign_item(Item, Wallet), #{}, #{})
            )
        end,
        Items
    ).

simple_signed_to_httpsig_test() ->
    Structured =
        hb_message:commit(
            #{ <<"test-tag">> => <<"test-value">> },
            #{ <<"priv-wallet">> => ar_wallet:new() },
            #{
                <<"commitment-device">> => <<"ans104@1.0">>
            }
        ),
    ?event({msg, Structured}),
    HTTPSig =
        hb_message:convert(
            Structured,
            <<"httpsig@1.0">>,
            <<"structured@1.0">>,
            #{}
        ),
    ?event({httpsig, HTTPSig}),
    Structured2 =
        hb_message:convert(
            HTTPSig,
            <<"structured@1.0">>,
            <<"httpsig@1.0">>,
            #{}
        ),
    ?event({decoded, Structured2}),
	Match = hb_message:match(Structured, Structured2, #{}),
    ?assert(Match),
    ?assert(hb_message:verify(Structured2, all, #{})),
    HTTPSig2 = hb_message:convert(Structured2, <<"httpsig@1.0">>, <<"structured@1.0">>, #{}),
    ?event({httpsig2, HTTPSig2}),
    ?assert(hb_message:verify(HTTPSig2, all, #{})),
    ?assert(hb_message:match(HTTPSig, HTTPSig2)).

unsorted_tag_map_test() ->
    TX =
        ar_bundles:sign_item(
            #tx{
                format = ans104,
                tags = [
                    {<<"z">>, <<"position-1">>},
                    {<<"a">>, <<"position-2">>}
                ],
                data = <<"data">>
            },
            ar_wallet:new()
        ),
    ?assert(ar_bundles:verify_item(TX)),
    ?event({tx, TX}),
    {ok, TABM} = dev_ans104:from(TX, #{}, #{}),
    ?event({tabm, TABM}),
    {ok, Decoded} = dev_ans104:to(TABM, #{}, #{}),
    ?event({decoded, Decoded}),
    ?assert(ar_bundles:verify_item(Decoded)).

field_and_tag_ordering_test() ->
    UnsignedTABM = #{
        <<"a">> => <<"value1">>,
        <<"z">> => <<"value2">>,
        <<"target">> => <<"NON-ID-TARGET">>
    },
    Wallet = hb:wallet(),
    SignedTABM = hb_message:commit(
        UnsignedTABM, #{<<"priv-wallet">> => Wallet}, <<"ans104@1.0">>),
    ?assert(hb_message:verify(SignedTABM)).

fields_as_tags_test() ->
    AnchorTag = crypto:strong_rand_bytes(32),
    TargetTag = crypto:strong_rand_bytes(32),
    AnchorField = crypto:strong_rand_bytes(32),
    TargetField = crypto:strong_rand_bytes(32),
    TX = #tx{        
        tags = [
            {<<"anchor">>, hb_util:encode(AnchorTag)},
            {<<"target">>, hb_util:encode(TargetTag)}
        ],
        anchor = AnchorField,
        target = TargetField
    },
    SignedTX = ar_bundles:sign_item(TX, hb:wallet()),
    ?event({signed_tx, SignedTX}),
    ?assert(ar_bundles:verify_item(SignedTX)),
    TABM = hb_util:ok(from(SignedTX, #{}, #{})),
    ?event({tabm, TABM}),
    ConvertedTX = hb_util:ok(to(TABM, #{}, #{})),
    ?event({converted_tx, ConvertedTX}),
    ?assert(ar_bundles:verify_item(ConvertedTX)),
    ?assertEqual(ConvertedTX, ar_tx:normalize(SignedTX)).

data_tag_with_data_test() ->
    Data = <<"myrealdata">>,
    TX = #tx{
        tags = [
            {<<"data">>, <<"tagdata">>}
        ],
        data = Data,
        data_size = byte_size(Data)
    },
    SignedTX = ar_bundles:sign_item(TX, hb:wallet()),
    ?event(debug_test, {signed_tx, SignedTX}),
    ?assert(ar_bundles:verify_item(SignedTX)),
    TABM = hb_util:ok(from(SignedTX, #{}, #{})),
    ?event(debug_test, {tabm, TABM}),
    ConvertedTX = hb_util:ok(to(TABM, #{}, #{})),
    ?event(debug_test, {converted_tx, ConvertedTX}),
    ?assert(ar_bundles:verify_item(ConvertedTX)),
    ?assertEqual(ConvertedTX, ar_tx:normalize(SignedTX)).

unsigned_lowercase_bundle_map_tags_test() ->
    UnsignedTABM = #{
        <<"a1">> => <<"value1">>,
        <<"c1">> => <<"value2">>,
        <<"data">> => #{
            <<"data">> => <<"testdata">>,
            <<"a2">> => <<"value2">>,
            <<"c2">> => <<"value3">>
        }
    },
    {ok, UnsignedTX} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    ?event({tx, UnsignedTX}),
    ?assertEqual([
        {<<"bundle-format">>, <<"binary">>},
        {<<"bundle-version">>, <<"2.0.0">>},
        {<<"bundle-map">>, <<"JmtD0fwFqJTK4P_XexVqBQdnDc0-C7FFIOge6GEOJE8">>},
        {<<"a1">>, <<"value1">>},
        {<<"c1">>, <<"value2">>}
    ], UnsignedTX#tx.tags),
    ?assert(UnsignedTX#tx.manifest =/= undefined),
    {ok, TABM} = dev_ans104:from(UnsignedTX, #{}, #{}),
    ?event(debug_test, {expected_tabm, {explicit, UnsignedTABM}}),
    ?event(debug_test, {tabm, {explicit, TABM}}),
    ?assertEqual(UnsignedTABM, TABM).

unsigned_mixedcase_bundle_list_tags_1_test() ->
    UnsignedTX = ar_tx:normalize(#tx{
        tags = [
            {<<"TagA1">>, <<"value1">>},
            {<<"TagA2">>, <<"value2">>},
            {<<"Bundle-Format">>, <<"binary">>},
            {<<"Bundle-Version">>, <<"2.0.0">>}
        ],
        data = [ 
            #tx{
                tags = [
                    {<<"TagB1">>, <<"value2">>},
                    {<<"TagB2">>, <<"value3">>}
                ],
                data = <<"item1_data">>
            }
        ]
    }),
    ?assertEqual([
        {<<"TagA1">>, <<"value1">>},
        {<<"TagA2">>, <<"value2">>},
        {<<"Bundle-Format">>, <<"binary">>},
        {<<"Bundle-Version">>, <<"2.0.0">>}
    ], UnsignedTX#tx.tags),
    {ok, UnsignedTABM} = dev_ans104:from(UnsignedTX, #{}, #{}),
    ?event(debug_test, {tabm, UnsignedTABM}),
    Commitment = hb_message:commitment(
        hb_util:human_id(UnsignedTX#tx.unsigned_id), UnsignedTABM),
    ?event(debug_test, {commitment, Commitment}),
    ExpectedCommitment = #{
        <<"committed">> => [<<"1">>, <<"taga1">>, <<"taga2">>],
        <<"original-tags">> => #{
            <<"1">> => #{ <<"name">> => <<"TagA1">>, <<"value">> => <<"value1">> },
            <<"2">> => #{ <<"name">> => <<"TagA2">>, <<"value">> => <<"value2">> },
            <<"3">> => #{ <<"name">> => <<"Bundle-Format">>, <<"value">> => <<"binary">> },
            <<"4">> => #{ <<"name">> => <<"Bundle-Version">>, <<"value">> => <<"2.0.0">> }
        }
    },
    ?assertEqual(
        ExpectedCommitment,
        hb_maps:with([<<"committed">>, <<"original-tags">>], Commitment, #{})),
    {ok, TX} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    ?event(debug_test, {expected_tx, UnsignedTX}),
    ?event(debug_test, {tx, TX}),
    ?assertEqual(UnsignedTX, TX),
    ok.

unsigned_mixedcase_bundle_list_tags_2_test() ->
    UnsignedTX = ar_tx:normalize(#tx{
        tags = [
            {<<"TagA1">>, <<"value1">>},
            {<<"TagA2">>, <<"value2">>},
            {<<"Bundle-Format">>, <<"binary">>},
            {<<"Bundle-Version">>, <<"2.0.0">>}
        ],
        data = #{
            <<"1">> => #tx{
                tags = [
                    {<<"TagB1">>, <<"value2">>},
                    {<<"TagB2">>, <<"value3">>}
                ],
                data = <<"item1_data">>
            }
        }
    }),
    ?event(debug_test, {unsigned_tx, UnsignedTX}),
    ?assertEqual([
        {<<"TagA1">>, <<"value1">>},
        {<<"TagA2">>, <<"value2">>},
        {<<"Bundle-Format">>, <<"binary">>},
        {<<"Bundle-Version">>, <<"2.0.0">>}
    ], UnsignedTX#tx.tags),
    {ok, UnsignedTABM} = dev_ans104:from(UnsignedTX, #{}, #{}),
    ?event(debug_test, {tabm, UnsignedTABM}),
    Commitment = hb_message:commitment(
        hb_util:human_id(UnsignedTX#tx.unsigned_id), UnsignedTABM),
    ?event(debug_test, {commitment, Commitment}),
    ExpectedCommitment = #{
        <<"committed">> => [<<"1">>, <<"taga1">>, <<"taga2">>],
        <<"original-tags">> => #{
            <<"1">> => #{ <<"name">> => <<"TagA1">>, <<"value">> => <<"value1">> },
            <<"2">> => #{ <<"name">> => <<"TagA2">>, <<"value">> => <<"value2">> },
            <<"3">> => #{ <<"name">> => <<"Bundle-Format">>, <<"value">> => <<"binary">> },
            <<"4">> => #{ <<"name">> => <<"Bundle-Version">>, <<"value">> => <<"2.0.0">> }
        }
    },
    ?assertEqual(
        ExpectedCommitment,
        hb_maps:with([<<"committed">>, <<"original-tags">>], Commitment, #{})),
    {ok, TX} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    ?event(debug_test, {tx, TX}),
    ?assertEqual(UnsignedTX, TX),
    ok.

unsigned_mixedcase_bundle_map_tags_test() ->
    UnsignedTX = ar_tx:normalize(#tx{
        tags = [
            {<<"bundle-map">>, <<"IJ9HnMqGT4qNc8_O_wZ5-3qTPHC2ZVXxsK03kDRoQw0">>},
            {<<"TagA1">>, <<"value1">>},
            {<<"TagA2">>, <<"value2">>},
            {<<"Bundle-Format">>, <<"binary">>},
            {<<"Bundle-Version">>, <<"2.0.0">>}
        ],
        data = #{
            <<"data">> => #tx{
                tags = [
                    {<<"TagB1">>, <<"value2">>},
                    {<<"TagB2">>, <<"value3">>}
                ],
                data = <<"item1_data">>
            }
        }
    }),
    ?event(debug_test, {unsigned_tx, UnsignedTX}),
    ?assertEqual([
        {<<"bundle-map">>, <<"IJ9HnMqGT4qNc8_O_wZ5-3qTPHC2ZVXxsK03kDRoQw0">>},
        {<<"TagA1">>, <<"value1">>},
        {<<"TagA2">>, <<"value2">>},
        {<<"Bundle-Format">>, <<"binary">>},
        {<<"Bundle-Version">>, <<"2.0.0">>}
    ], UnsignedTX#tx.tags),
    {ok, UnsignedTABM} = dev_ans104:from(UnsignedTX, #{}, #{}),
    ?event(debug_test, {tabm, UnsignedTABM}),
    Commitment = hb_message:commitment(
        hb_util:human_id(UnsignedTX#tx.unsigned_id), UnsignedTABM),
    ?event(debug_test, {commitment, Commitment}),
    ExpectedCommitment = #{
        <<"committed">> => [<<"data">>, <<"taga1">>, <<"taga2">>],
        <<"original-tags">> => #{
            <<"1">> => #{ <<"name">> => <<"bundle-map">>, <<"value">> => <<"IJ9HnMqGT4qNc8_O_wZ5-3qTPHC2ZVXxsK03kDRoQw0">> },
            <<"2">> => #{ <<"name">> => <<"TagA1">>, <<"value">> => <<"value1">> },
            <<"3">> => #{ <<"name">> => <<"TagA2">>, <<"value">> => <<"value2">> },
            <<"4">> => #{ <<"name">> => <<"Bundle-Format">>, <<"value">> => <<"binary">> },
            <<"5">> => #{ <<"name">> => <<"Bundle-Version">>, <<"value">> => <<"2.0.0">> }
        }
    },
    ?assertEqual(
        ExpectedCommitment,
        hb_maps:with([<<"committed">>, <<"original-tags">>], Commitment, #{})),
    {ok, TX} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    ?event(debug_test, {tx, TX}),
    ?assertEqual(UnsignedTX, TX),
    ok.

signed_lowercase_bundle_map_tags_test() ->
    Wallet = ar_wallet:new(),
    UnsignedTABM = #{
        <<"a1">> => <<"value1">>,
        <<"c1">> => <<"value2">>,
        <<"data">> => #{
            <<"data">> => <<"testdata">>,
            <<"a2">> => <<"value2">>,
            <<"c2">> => <<"value3">>
        }
    },
    {ok, UnsignedTX} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    SignedTX = ar_bundles:sign_item(UnsignedTX, Wallet),
    ?event({tx, SignedTX}),
    ?assertEqual([
        {<<"bundle-format">>, <<"binary">>},
        {<<"bundle-version">>, <<"2.0.0">>},
        {<<"bundle-map">>, <<"JmtD0fwFqJTK4P_XexVqBQdnDc0-C7FFIOge6GEOJE8">>},
        {<<"a1">>, <<"value1">>},
        {<<"c1">>, <<"value2">>}
    ], SignedTX#tx.tags),
    ?assert(SignedTX#tx.manifest =/= undefined),
    {ok, SignedTABM} = dev_ans104:from(SignedTX, #{}, #{}),
    ?event({signed_tabm, SignedTABM}),
    % Recursively exclude commitments from the SignedTABM for the match test.
    ?assert(hb_message:match(UnsignedTABM, SignedTABM, only_present, #{})),
    Commitment = hb_message:commitment(
        hb_util:human_id(SignedTX#tx.id), SignedTABM),
    ?event({commitment, Commitment}),
    ExpectedCommitment = #{
        <<"committed">> => [<<"data">>, <<"a1">>, <<"c1">>],
        <<"bundle-format">> => <<"binary">>,
        <<"bundle-version">> => <<"2.0.0">>,
        <<"bundle-map">> => <<"JmtD0fwFqJTK4P_XexVqBQdnDc0-C7FFIOge6GEOJE8">>
    },
    ?assertEqual(
        ExpectedCommitment, 
        hb_maps:with([
            <<"committed">>,
            <<"bundle-format">>,
            <<"bundle-version">>,
            <<"bundle-map">>], Commitment, #{})),

    {ok, TX} = dev_ans104:to(SignedTABM, #{}, #{}),
    ?event({tx, TX}),
    ?assert(ar_bundles:verify_item(TX)),
    ?assertEqual(SignedTX, TX).

signed_mixedcase_bundle_map_tags_test() ->
    Wallet = ar_wallet:new(),
    UnsignedTABM = #{
        <<"taga1">> => <<"value1">>,
        <<"taga2">> => <<"value2">>,
        <<"data">> => #{
            <<"data">> => <<"testdata">>,
            <<"tagb1">> => <<"value1">>,
            <<"tagb2">> => <<"value2">>
        }
    },
    {ok, UnsignedTX0} = dev_ans104:to(UnsignedTABM, #{}, #{}),
    % Force some of the bundle tags to be out of order and mixed case. Once
    % we sign this version of the transaction, the ordering and casing should
    % be locked in and preserved across future conversions.
    UnsignedTX = UnsignedTX0#tx{ tags = [
        {<<"bundle-map">>, <<"mlOQnRTom7Jlg_UdXk6n_dMMc5h-bUvoTo_QguH7AOE">>},
        {<<"TagA1">>, <<"value1">>},
        {<<"TagA2">>, <<"value2">>},
        {<<"Bundle-Format">>, <<"binary">>},
        {<<"Bundle-Version">>, <<"2.0.0">>}
    ]},
    ?event(debug_test, {unsigned_tx, UnsignedTX}),
    SignedTX = ar_bundles:sign_item(UnsignedTX, Wallet),
    ?event(debug_test, {signed_tx, SignedTX}),
    ?assertEqual([
        {<<"bundle-map">>, <<"mlOQnRTom7Jlg_UdXk6n_dMMc5h-bUvoTo_QguH7AOE">>},
        {<<"TagA1">>, <<"value1">>},
        {<<"TagA2">>, <<"value2">>},
        {<<"Bundle-Format">>, <<"binary">>},
        {<<"Bundle-Version">>, <<"2.0.0">>}
    ], SignedTX#tx.tags),
    ?assert(SignedTX#tx.manifest =/= undefined),
    {ok, SignedTABM} = dev_ans104:from(SignedTX, #{}, #{}),
    ?event(debug_test, {signed_tabm, SignedTABM}),
    % Recursively exclude commitments from the SignedTABM for the match test.
    ?assert(hb_message:match(UnsignedTABM, SignedTABM, only_present, #{})),
    Commitment = hb_message:commitment(
        hb_util:human_id(SignedTX#tx.id), SignedTABM),
    ?event(debug_test, {commitment, Commitment}),
    ExpectedCommitment = #{
        <<"committed">> => [<<"data">>, <<"taga1">>, <<"taga2">>],
        <<"bundle-format">> => <<"binary">>,
        <<"bundle-version">> => <<"2.0.0">>,
        <<"bundle-map">> => <<"mlOQnRTom7Jlg_UdXk6n_dMMc5h-bUvoTo_QguH7AOE">>,
        <<"original-tags">> => #{
            <<"1">> => #{ <<"name">> => <<"bundle-map">>, <<"value">> => <<"mlOQnRTom7Jlg_UdXk6n_dMMc5h-bUvoTo_QguH7AOE">> },
            <<"2">> => #{ <<"name">> => <<"TagA1">>, <<"value">> => <<"value1">> },
            <<"3">> => #{ <<"name">> => <<"TagA2">>, <<"value">> => <<"value2">> },
            <<"4">> => #{ <<"name">> => <<"Bundle-Format">>, <<"value">> => <<"binary">> },
            <<"5">> => #{ <<"name">> => <<"Bundle-Version">>, <<"value">> => <<"2.0.0">> }
        }
    },
    ?assertEqual(
        ExpectedCommitment, 
        hb_maps:with([
            <<"committed">>,
            <<"bundle-format">>,
            <<"bundle-version">>,
            <<"bundle-map">>,
            <<"original-tags">>], Commitment, #{})),
    {ok, TX} = dev_ans104:to(SignedTABM, #{}, #{}),
    ?event(debug_test, {tx, TX}),
    ?assert(ar_bundles:verify_item(TX)),
    ?assertEqual(SignedTX, TX).

bundle_commitment_test() ->
    test_bundle_commitment(unbundled, unbundled, unbundled),
    test_bundle_commitment(unbundled, bundled, unbundled),
    test_bundle_commitment(unbundled, unbundled, bundled),
    test_bundle_commitment(unbundled, bundled, bundled),
    test_bundle_commitment(bundled, unbundled, unbundled),
    test_bundle_commitment(bundled, bundled, unbundled),
    test_bundle_commitment(bundled, unbundled, bundled),
    test_bundle_commitment(bundled, bundled, bundled),
    ok.

test_bundle_commitment(Commit, Encode, Decode) ->
    Opts = #{ <<"priv-wallet">> => hb:wallet(), <<"store">> => hb_test_utils:test_store() },
    Structured = #{ <<"list">> => [1, 2, 3] },
    ToBool = fun(unbundled) -> false; (bundled) -> true end,
    Label = lists:flatten(io_lib:format("~p -> ~p -> ~p",
        [Commit, Encode, Decode])),

    Committed = hb_message:commit(
        Structured,
        Opts,
        #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => ToBool(Commit) }),
    ?event(debug_test, {committed, Label, {explicit, Committed}}),
    ?assert(hb_message:verify(Committed, all, Opts), Label),
    {ok, _, CommittedCommitment} = hb_message:commitment(
        #{ <<"type">> => ?RSA_SIGN_TYPE }, Committed, Opts),
    ?assertEqual(
        [<<"list">>], hb_maps:get(<<"committed">>, CommittedCommitment, not_found, Opts),
        Label),
    ?assertEqual(ToBool(Commit),
        hb_util:atom(hb_ao:get(<<"bundle">>, CommittedCommitment, false, Opts)),
        Label),
    
    Encoded = hb_message:convert(Committed,
        #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => ToBool(Encode) },
        <<"structured@1.0">>,
        Opts),
    ?event(debug_test, {encoded, Label, {explicit, Encoded}}),
    ?assert(ar_bundles:verify_item(Encoded), Label),
    %% IF the input message is unbundled, #tx.data should be empty.
    ?assertEqual(ToBool(Commit), Encoded#tx.data /= <<>>, Label),

    Decoded = hb_message:convert(Encoded,
        #{ <<"device">> => <<"structured@1.0">>, <<"bundle">> => ToBool(Decode) },
        <<"ans104@1.0">>,
        Opts),
    ?event(debug_test, {decoded, Label, {explicit, Decoded}}),
    ?assert(hb_message:verify(Decoded, all, Opts), Label),
    {ok, _, DecodedCommitment} = hb_message:commitment(
        #{ <<"type">> => ?RSA_SIGN_TYPE }, Decoded, Opts),
    ?assertEqual(
        [<<"list">>], hb_maps:get(<<"committed">>, DecodedCommitment, not_found, Opts),
        Label),
    ?assertEqual(ToBool(Commit),
        hb_util:atom(hb_ao:get(<<"bundle">>, DecodedCommitment, false, Opts)),
        Label),
    case Commit of
        unbundled ->
            ?assertNotEqual([1, 2, 3], maps:get(<<"list">>, Decoded, Opts), Label);
        bundled ->
            ?assertEqual([1, 2, 3], maps:get(<<"list">>, Decoded, Opts), Label)
    end,
    ok.

bundle_uncommitted_test() ->
    test_bundle_uncommitted(unbundled, unbundled),
    test_bundle_uncommitted(unbundled, bundled),
    test_bundle_uncommitted(bundled, unbundled),
    test_bundle_uncommitted(bundled, bundled),
    ok.

test_bundle_uncommitted(Encode, Decode) ->
    Opts = #{},
    Structured = #{ <<"list">> => [1, 2, 3] },
    ToBool = fun(unbundled) -> false; (bundled) -> true end,
    Label = lists:flatten(io_lib:format("~p -> ~p", [Encode, Decode])),

    Encoded = hb_message:convert(Structured,
        #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => ToBool(Encode) },
        <<"structured@1.0">>,
        Opts),
    ?event(debug_test, {encoded, Label, {explicit, Encoded}}),
    %% IF the input message is unbundled, #tx.data should be empty.
    ?assertEqual(ToBool(Encode), Encoded#tx.data /= <<>>, Label),

    Decoded = hb_message:convert(Encoded,
        #{ <<"device">> => <<"structured@1.0">>, <<"bundle">> => ToBool(Decode) },
        <<"ans104@1.0">>,
        Opts),
    ?event(debug_test, {decoded, Label, {explicit, Decoded}}),
    case Encode of
        unbundled ->
            ?assertNotEqual([1, 2, 3], maps:get(<<"list">>, Decoded, Opts), Label);
        bundled ->
            ?assertEqual([1, 2, 3], maps:get(<<"list">>, Decoded, Opts), Label)
    end,
    ok.

%% @doc An item that links its nested messages is not bundled, even when its
%% data bundles a value too large for a tag: it verifies once its links are
%% loaded, and can be bundled into another item.
unbundled_with_large_value_test() ->
    Opts = #{ <<"priv-wallet">> => hb:wallet(), <<"store">> => hb_test_utils:test_store() },
    Signed =
        hb_message:commit(
            #{
                <<"large">> => binary:copy(<<"a">>, ?MAX_TAG_VALUE_SIZE + 1),
                <<"nested">> => #{ <<"key">> => <<"value">> }
            },
            Opts,
            #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => false }
        ),
    Loaded = hb_cache:ensure_all_loaded(Signed, Opts),
    ?assert(hb_message:verify(Loaded, all, Opts)),
    Outer =
        hb_message:commit(
            #{ <<"signed">> => Signed },
            Opts,
            #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => true }
        ),
    ?assert(hb_message:verify(Outer, all, Opts)),
    % The message of the `data' key is linked from the data, not a tag.
    WithData =
        hb_message:commit(
            #{
                <<"large">> => binary:copy(<<"a">>, ?MAX_TAG_VALUE_SIZE + 1),
                <<"data">> => #{ <<"key">> => <<"value">> }
            },
            Opts,
            #{ <<"device">> => <<"ans104@1.0">>, <<"bundle">> => false }
        ),
    ?assert(hb_message:verify(WithData, all, Opts)).

%% @doc An item whose two tags are one Avro block with a negative count
%% verifies, as its signature is over its own bytes. Its message, read back
%% from the cache, verifies and encodes to those bytes: its commitment gives
%% the Avro form of the tags.
negative_count_tags_test() ->
    Opts = #{ <<"store">> => hb_test_utils:test_store() },
    Bytes = negative_count_tags_item(),
    TX = ar_bundles:deserialize(Bytes),
    ?assert(ar_bundles:verify_item(TX)),
    Msg = hb_message:convert(TX, <<"structured@1.0">>, <<"ans104@1.0">>, Opts),
    {ok, _} = hb_cache:write(Msg, Opts),
    {ok, Read} =
        hb_cache:read(<<"HPp5H2XTmvAiK876viOXKSPfjVaaGZMv9lVRVZLwRbs">>, Opts),
    ?assert(hb_message:verify(Read, all, Opts)),
    Item =
        hb_message:convert(Read, <<"ans104@1.0">>, <<"structured@1.0">>, Opts),
    ?assertEqual(Bytes, ar_bundles:serialize(Item)).

%% @doc Return the bytes of item `HPp5H2XTmvAiK876viOXKSPfjVaaGZMv9lVRVZLwRbs'
%% of block 2015345, signed with an Ethereum key. Its two tags are one Avro
%% block with the count -2, then 0.
negative_count_tags_item() ->
    hb_util:decode(<<
        "AwB--B5F_av9ekG13exbP2yJnDmsS-cB-qZL9TJrnQ2sqV9S_PN0p0DTVEzNCzQf2M1Flg"
        "tsYpESbQaniUCZ5SfWHATXm1gfiCt0U3j5kbDqEdiIKLS0o4rrzjVRq5tzfnQpI_1yzwlv"
        "bfs2pdN7dCbqjLYPqZ75uc80agUpHBx2Rdk1AAACAAAAAAAAAHcAAAAAAAAAA-YBEklQRl"
        "MtSGFzaHZiYWZrcmVpY3J0bnUzcG5zYWF0YW12M2hsc3hxYmo0NTM3bGZvc3V3aGZvdmEz"
        "MnIybmlqdmlxZGxvdRhDb250ZW50LVR5cGU-YXBwbGljYXRpb24vanNvbjsgY2hhcnNldD"
        "11dGYtOAB7ImFkZHJlc3MiOiIweGI1M0Y1MWVGYTMxNkM3NzYxODgwZjJlYzBhZDRlNzBm"
        "NzVhMjNFNzkiLCJzaWciOiIweDA1ODlmY2NhZWZiZjFjNGUwNGQxZTQ5MWQ3ZDY0MDYzMj"
        "M5OWJjMGMyM2FjMWJiMTMwZTFhODk1MjVmNDAxZjAxNTlmNTRmMjgwNjlmMDc3MDNiYjU3"
        "NzhhNzc3MjI3M2EwNDdmMzkxODlkYTQ2ZGMxZTYxZmEyMGY1ZmUyMWRkMWMiLCJoYXNoIj"
        "oiMHg0NGRjYjkwMWMzY2QxZTcyYWVjMjU5MjE4ZTg3ZjRjZmY1MmMxNDAxY2YyN2ExNDdm"
        "MzRiNTA4NzE3MjJkYjg5IiwiZGF0YSI6eyJkb21haW4iOnsibmFtZSI6InNuYXBzaG90Ii"
        "widmVyc2lvbiI6IjAuMS40In0sInR5cGVzIjp7IkFsaWFzIjpbeyJuYW1lIjoiZnJvbSIs"
        "InR5cGUiOiJhZGRyZXNzIn0seyJuYW1lIjoiYWxpYXMiLCJ0eXBlIjoiYWRkcmVzcyJ9LH"
        "sibmFtZSI6InRpbWVzdGFtcCIsInR5cGUiOiJ1aW50NjQifV19LCJtZXNzYWdlIjp7ImZy"
        "b20iOiIweGI1M0Y1MWVGYTMxNkM3NzYxODgwZjJlYzBhZDRlNzBmNzVhMjNFNzkiLCJhbG"
        "lhcyI6IjB4MTExM0JFMGEyODEyMzQyMThmOTdkRjEyQkE0RkVDQTQ1ZDgwOTQ3NyIsInRp"
        "bWVzdGFtcCI6MTc5MTIzNTU4N319fQ"
    >>).

