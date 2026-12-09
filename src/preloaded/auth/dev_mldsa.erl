%%% @doc The committer of an ML-DSA-65 key. Its URI is `mldsa:<id>', or
%%% `uri-mldsa-<id>' in host form. The ID is lowercase unpadded base32 of
%%% SHA-256("ml-dsa-65" || 0x00 || public key). The committer holds the raw
%%% public key as `owner' and its 32-byte signing seed as `d' in `priv'.
%%% The provider signs the codec's signature base with pure ML-DSA-65 and
%%% the empty context.
-module(dev_mldsa).
-implements(<<"mldsa@1.0">>).
-device_libraries([lib_did]).
-export([from/3, to/3, commit/3, verify/3]).
-include("include/ar.hrl").

%% @doc Read the public identity from either form of its URI.
from(Base = #{ <<"body">> := _ }, #{ <<"type">> := <<"uri">> }, Opts) ->
    maybe
        {ok, _} ?= identity(Base, Opts),
        {ok, Base}
    end.

%% @doc Write the URI of a signing key or of a resolved public identity.
to(Key, #{ <<"type">> := <<"uri">> } = Req, Opts) ->
    maybe
        {ok, Name = <<"uri-mldsa-", ID/binary>>} ?= identity(Key, Opts),
        case hb_maps:get(<<"characters">>, Req, <<"all">>, Opts) of
            <<"host">> -> {ok, Name};
            _ -> {ok, <<"mldsa:", ID/binary>>}
        end
    end;
to(_, _, _) -> {error, invalid_key}.

%% @doc Sign with the private seed and check that it belongs to the owner.
commit(Key = #{ <<"priv">> := #{ <<"d">> := Seed } },
        Req = #{ <<"type">> := Type = ?MLDSA65_SIGN_TYPE, <<"body">> := Body }, Opts)
        when byte_size(Seed) =:= 32 ->
    maybe
        <<Owner:?MLDSA65_PUBLIC_SIZE/binary>> ?= hb_maps:get(<<"owner">>, Key, undefined, Opts),
        Wallet = Key#{ <<"type">> => hb_maps:get(<<"type">>, Key, Type, Opts), <<"owner">> => Owner },
        try lib_did:commit(Wallet, Req#{ <<"body">> => hb_cache:ensure_loaded(Body, Opts) })
        catch
            throw:{invalid_signature_type, _} -> {error, #{ <<"error">> => <<"unsupported-key-type">> }};
            error:invalid_key_pair -> {error, invalid_key_pair};
            error:_ -> {error, mldsa_signing_failed}
        end
    else
        _ -> {error, invalid_signing_key}
    end;
commit(_, _, _) -> {error, invalid_signing_key}.

%% @doc Bind the signature's key to the identity named by the commitment.
verify(Key, Req = #{ <<"type">> := ?MLDSA65_SIGN_TYPE, <<"owner">> := _,
        <<"body">> := _, <<"signature">> := _ }, Opts) ->
    maybe
        ?MLDSA65_SIGN_TYPE ?= hb_maps:get(<<"type">>, Key, ?MLDSA65_SIGN_TYPE, Opts),
        {ok, Name} ?= identity(Key, Opts),
        true ?= hb_committer:matches_commitment(Name, Req, Opts),
        Fields = [<<"type">>, <<"owner">>, <<"body">>, <<"signature">>],
        Evidence = maps:from_list([{K, hb_maps:get(K, Req, undefined, Opts)} || K <- Fields]),
        lib_did:verify(Name, Evidence, fun key_address/2)
    else
        _ -> {ok, false}
    end;
verify(_, _, _) -> {ok, false}.

%% @doc Read the public identity from its URI body or stored public key.
identity(#{ <<"body">> := Body }, Opts) ->
    case hb_cache:ensure_loaded(Body, Opts) of
        ID when is_binary(ID) ->
            hb_committer:name(<<"mldsa:", ID/binary>>);
        _ -> {error, invalid_key}
    end;
identity(Key, Opts) when is_map(Key) ->
    key_address(hb_maps:get(<<"owner">>, Key, undefined, Opts), mldsa65);
identity(_, _) -> {error, invalid_key}.

%% @doc Bind the parameter set and public key to a case-insensitive ID.
key_address(Owner, mldsa65) when byte_size(Owner) =:= ?MLDSA65_PUBLIC_SIZE ->
    {ok, ar_wallet:to_address(Owner, mldsa65)};
key_address(_, _) -> {error, invalid_key}.
