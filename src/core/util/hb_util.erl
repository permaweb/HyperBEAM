%% @doc A collection of utility functions for building with HyperBEAM.
-module(hb_util).
-export([int/1, float/1, atom/1, bin/1, list/1, map/1, bool/1, bool_int/1]).
-export([safe_int/1]).
-export([ceil_int/2, floor_int/2]).
-export([id/1, id/2, native_id/1, human_id/1, human_int/1, to_hex/1]).
-export([is_human_id/1]).
-export([remove_scheme_prefix/1]).
-export([key_to_atom/1, key_to_atom/2, binary_to_strings/1]).
-export([encode/1, decode/1, decode/2, safe_encode/1, safe_decode/1]).
-export([is_printable_string/1]).
-export([find_value/2, find_value/3]).
-export([deep_merge/3, deep_set/4, deep_get/3, deep_get/4]).
-export([number/1, list_to_numbered_message/1]).
-export([find_target_path/2, template_matches/3]).
-export([is_ordered_list/2, message_to_ordered_list/1, message_to_ordered_list/2]).
-export([numbered_keys_to_list/2]).
-export([is_string_list/1, list_replace/3, list_without/2, list_with/2]).
-export([to_sorted_list/1, to_sorted_list/2, to_sorted_keys/1, to_sorted_keys/2]).
-export([hd/1, hd/2, hd/3]).
-export([remove_common/2, to_lower/1]).
-export([maybe_throw/2]).
-export([is_hb_module/1, is_hb_module/2, all_hb_modules/0]).
-export([ok/1, ok/2, ok_or/2, until/1, until/2, until/3, wait_until/2]).
-export([count/2, mean/1, stddev/1, variance/1, weighted_random/1, shuffle/1]).
-export([unique/1]).
-export([split_depth_string_aware/2, split_depth_string_aware_single/2]).
-export([unquote/1, split_escaped_single/2]).
-export([check_size/2, check_value/2, check_type/2, ok_or_throw/3]).
-export([all_atoms/0, binary_is_atom/1]).
-export([lowercase_key/1]).
-export([base58_encode/1, base58_decode/1, atom_to_dashed_binary/1]).
-export([committer_address/1, raw_address/1]).
-include("include/hb.hrl").

-include_lib("eunit/include/eunit.hrl").

%%% The alphabet of base58, in the order of its digits.
-define(BASE58_ALPHABET,
    <<"123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz">>).

%%% Simple type coercion functions, useful for quickly turning inputs from the
%%% HTTP API into the correct types for the HyperBEAM runtime, if they are not
%%% annotated by the user.

%% @doc Coerce a string to an integer.
int(Str) when is_binary(Str) ->
    binary_to_integer(Str);
int(Str) when is_list(Str) ->
    list_to_integer(Str);
int(Int) when is_integer(Int) ->
    Int.

%% @doc Safely coerce a string to an integer, returning an ok or error tuple.
safe_int(Value) ->
    try
        Integer = int(Value),
        {ok, Integer}
    catch
        _:_ -> {error, invalid}
    end.

%% @doc Coerce a string to a float.
float(Str) when is_binary(Str) ->
    list_to_float(binary_to_list(Str));
float(Str) when is_list(Str) ->
    list_to_float(Str);
float(Float) when is_float(Float) ->
    Float;
float(Int) when is_integer(Int) ->
    Int / 1.

%% @doc Coerce a string to an atom.
atom(Str) when is_binary(Str) ->
    list_to_existing_atom(binary_to_list(Str));
atom(Str) when is_list(Str) ->
    list_to_existing_atom(Str);
atom(Atom) when is_atom(Atom) ->
    Atom;
atom(#{<<"ao-result">> := Key} = Result) ->
    atom(maps:get(Key, Result)).

%% @doc Coerce a value to a binary.
bin(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
bin(Value) when is_integer(Value) ->
    integer_to_binary(Value);
bin(Value) when is_float(Value) ->
    float_to_binary(Value, [{decimals, 10}, compact]);
bin(Value) when is_list(Value) ->
    list_to_binary(Value);
bin(Value) when is_binary(Value) ->
    Value.

%% @doc Coerce a value to a boolean.
bool(Value) ->
    case Value of
        true -> true;
        false -> false;
        <<"true">> -> true;
        <<"false">> -> false;
        <<"1">> -> true;
        <<"0">> -> false;
        1 -> true;
        0 -> false;
        _ -> false
    end.

%% @doc Coerce a boolean to 1 or 0.
bool_int(true) -> 1;
bool_int(false) -> 0.

%% @doc Coerce a value to a string list.
list(Value) when is_binary(Value) ->
    binary_to_list(Value);
list(Value) when is_list(Value) -> Value;
list(Value) when is_atom(Value) -> atom_to_list(Value).

%% @doc Ensure that a value is a map. Only supports maps and lists of key-value
%% pairs.
map(Value) when is_list(Value) ->
    maps:from_list(Value);
map(Value) when is_map(Value) ->
    Value.

%% @doc: rounds IntValue up to the nearest multiple of Nearest.
%% Rounds up even if IntValue is already a multiple of Nearest.
ceil_int(IntValue, Nearest) ->
	IntValue - (IntValue rem Nearest) + Nearest.

%% @doc: rounds IntValue down to the nearest multiple of Nearest.
%% Doesn't change IntValue if it's already a multiple of Nearest.
floor_int(IntValue, Nearest) ->
	IntValue - (IntValue rem Nearest).

%% @doc Unwrap a tuple of the form `{ok, Value}', or throw/return, depending on
%% the value of the `error_strategy' option.
ok(Value) -> ok(Value, #{}).
ok({ok, Value}, _Opts) -> Value;
ok(Other, Opts) when is_map(Opts) ->
    case hb_opts:get(error_strategy, throw, Opts) of
        throw -> throw({unexpected, Other});
        _ -> {unexpected, Other}
    end.

%% @doc Unwrap a tuple of the form `{ok, Value}', returning `Default' if the
%% value is not `{ok, _}'.
ok_or({ok, Value}, _Default) -> Value;
ok_or(_Other, Default) -> Default.

%% @doc Utility function to wait for a condition to be true. Optionally,
%% you can pass a function that will be called with the current count of
%% iterations, returning an integer that will be added to the count. Once the
%% condition is true, the function will return the count.
until(Condition) ->
    until(Condition, 0).
until(Condition, Count) ->
    until(Condition, fun() -> receive after 100 -> 1 end end, Count).
until(Condition, Fun, Count) ->
    case Condition() of
        false ->
            case apply(Fun, hb_device:truncate_args(Fun, [Count])) of
                {count, AddToCount} ->
                    until(Condition, Fun, Count + AddToCount);
                _ ->
                    until(Condition, Fun, Count + 1)
            end;
        true -> Count
    end.

%% @doc Wait until a condition function returns true or timeout is reached.
%% The condition function is polled every 100ms by default.
%% Returns true if the condition was met, false if timeout was reached.
wait_until(ConditionFun, TimeoutMs) ->
    StartTime = erlang:system_time(millisecond),
    until(
        fun() ->
            case ConditionFun() of
                true -> true;
                false ->
                    CurrentTime = erlang:system_time(millisecond),
                    CurrentTime - StartTime >= TimeoutMs
            end
        end
    ),
    %% Check one more time to determine if we succeeded or timed out
    ConditionFun().

%% @doc Return the human-readable form of an ID of a message when given either
%% a message explicitly, raw encoded ID, or an Erlang Arweave `tx' record.
id(Item) -> id(Item, unsigned).
id(#tx{ format = ans104 } = TX, Type) when is_record(TX, tx) ->
    encode(ar_bundles:id(TX, Type));
id(TX, Type) when is_record(TX, tx) ->
    encode(ar_tx:id(TX, Type));
id(Map, Type) when is_map(Map) ->
    hb_message:id(Map, Type);
id(Bin, _) when is_binary(Bin) andalso byte_size(Bin) == 43 ->
    Bin;
id(Bin, _) when is_binary(Bin) andalso byte_size(Bin) == 32 ->
    encode(Bin);
id(Data, Type) when is_list(Data) ->
    id(list_to_binary(Data), Type).

%% @doc Convert a binary to a lowercase.
%% Pure-ASCII binaries take the fast `hb_util_string' NIF path (identical to
%% `string:lowercase' for ASCII). Anything with a byte >= 0x80 is delegated to
%% `string:lowercase', preserving its exact Unicode folding and its `badarg'
%% throw on invalid UTF-8.
to_lower(Str) when is_binary(Str) ->
    case hb_util_string:lowercase(Str) of
        non_ascii -> string:lowercase(Str);
        Lowered -> Lowered
    end;
to_lower(Str) ->
    string:lowercase(Str).

%% @doc Lowercase a key as `structured@1.0' does. Unlike `to_lower/1', only
%% the ASCII capitals A-Z change: every other byte is kept, so every node gives
%% the same key. A key that is not a binary is kept.
lowercase_key(Key) when is_binary(Key) ->
    case hb_util_string:lowercase(Key) of
        non_ascii -> << <<(lowercase_byte(C))>> || <<C>> <= Key >>;
        Lowered -> Lowered
    end;
lowercase_key(Key) -> Key.

%% @doc Lowercase an ASCII capital; keep any other byte.
lowercase_byte(C) when C >= $A, C =< $Z -> C bor 32;
lowercase_byte(C) -> C.

%% @doc Remove a `scheme:' prefix from a binary key.
remove_scheme_prefix(KeyID) ->
    case binary:split(KeyID, <<":">>) of
        [_Scheme, Key] -> Key;
        [Key] -> Key
    end.

%% @doc Is the given term a string list?
is_string_list(MaybeString) ->
    lists:all(fun is_integer/1, MaybeString).

%% @doc Given a map or KVList, return a deterministically sorted list of its
%% key-value pairs.
to_sorted_list(Msg) ->
    to_sorted_list(Msg, #{}).
to_sorted_list(Msg, Opts) when is_map(Msg) ->
	to_sorted_list(hb_maps:to_list(Msg, Opts), Opts);
to_sorted_list(Msg = [{_Key, _} | _], _Opts) when is_list(Msg) ->
	lists:sort(fun({Key1, _}, {Key2, _}) -> Key1 < Key2 end, Msg);
to_sorted_list(Msg, _Opts) when is_list(Msg) ->
	lists:sort(fun(Key1, Key2) -> Key1 < Key2 end, Msg).

%% @doc Given a map or KVList, return a deterministically ordered list of its keys.
to_sorted_keys(Msg) ->
	to_sorted_keys(Msg, #{}).
to_sorted_keys(Msg, Opts) when is_map(Msg) ->
    to_sorted_keys(hb_maps:keys(Msg, Opts), Opts);
to_sorted_keys(Msg, _Opts) when is_list(Msg) ->
    lists:sort(fun(Key1, Key2) -> Key1 < Key2 end, Msg).

%% @doc Convert keys in a map to atoms, lowering `-' to `_'.
key_to_atom(Key) -> key_to_atom(Key, existing).
key_to_atom(Key, _Mode) when is_atom(Key) -> Key;
key_to_atom(Key, Mode) ->
    WithoutDashes =
        case hb_util_string:key_chars(Key) of
            non_ascii ->
                string:lowercase(binary:replace(Key, <<"-">>, <<"_">>, [global]));
            Chars ->
                Chars
        end,
    case Mode of
        new_atoms -> binary_to_atom(WithoutDashes, utf8);
        _ -> binary_to_existing_atom(WithoutDashes, utf8)
    end.

%% @doc Convert a human readable ID to a native binary ID. If the ID is already
%% a native binary ID, it is returned as is. The last of the 43 characters of a
%% human readable ID has 2 bits that its 32 bytes do not use, so 4 forms decode
%% to the same bytes: any form but the one that `human_id/1' gives raises.
native_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 43 ->
    Native = decode(Bin),
    Bin = encode(Native),
    Native;
native_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 32 ->
    Bin;
native_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 42 ->
    Bin.

%% @doc Convert a native binary ID to a human readable ID. If the ID is already
%% a human readable ID or an Ethereum address, it is returned as is. An
%% ML-DSA account is returned in its canonical host form.
human_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 32 ->
    encode(Bin);
human_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 44 ->
    Bin;
human_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 43 ->
    Bin;
human_id(Bin) when is_binary(Bin) andalso byte_size(Bin) == 42 ->
    Bin;
human_id(<<"mldsa:", ID:52/binary>>) ->
    human_id(<<"uri-mldsa-", ID/binary>>);
human_id(<<"uri-mldsa-", _:52/binary>> = Name) ->
    {ok, Name} = hb_committer:name(Name),
    Name.

%% @doc Convert a committer to the form that Lua and AOS code read. The
%% `did-ar@1.0' committer of an Arweave address becomes the address. Any other
%% committer is returned as it is.
committer_address(Committer) ->
    case hb_committer:address(Committer) of
        {ok, Address} -> Address;
        error -> Committer
    end.

%% @doc The raw address of a committer, the address that a key had before
%% committers had URIs: that of an Arweave key, or the address at the end of a
%% `did:pkh:' account in either form -- `0x' and the checksummed hex of an
%% Ethereum key, or the base58 key of a Solana key.
raw_address(Committer) ->
    case hb_committer:account(Committer) of
        {ok, Account} -> lists:last(binary:split(Account, <<":">>, [global]));
        error -> committer_address(Committer)
    end.

%% @doc Check whether a binary is a human-readable ID: the base64url encoding
%% of 32 bytes, as `human_id/1' returns it.
is_human_id(Bin) when byte_size(Bin) == 43 ->
    case safe_decode(Bin) of
        {ok, ID} -> encode(ID) =:= Bin;
        {error, invalid} -> false
    end;
is_human_id(_Value) ->
    false.

%% @doc Add `,' characters to a number every 3 digits to make it human readable.
human_int(Float) when is_float(Float) ->
    human_int(erlang:round(Float));
human_int(Int) ->
    lists:reverse(add_commas(lists:reverse(integer_to_list(Int)))).

add_commas([A,B,C,Z|Rest]) -> [A,B,C,$,|add_commas([Z|Rest])];
add_commas(List) -> List.

%% @doc Encode a binary or iolist to URL safe base64 binary string.
encode(Bin) when is_binary(Bin) ->
    b64veryfast:encode64_url(Bin);
encode(List) when is_list(List) ->
    b64veryfast:encode64_url(iolist_to_binary(List));
encode(_) ->
    error(badarg).

%% @doc Decode a URL safe base64 binary or iolist into a binary. Uses the
%% unchecked decoder: the input is assumed to be valid base64url (as produced
%% by `encode/1'), so malformed input yields garbage rather than reliably
%% raising.
decode(Bin) when is_binary(Bin) ->
    b64veryfast:decode64_url_unchecked(Bin);
decode(List) when is_list(List) ->
    b64veryfast:decode64_url_unchecked(iolist_to_binary(List));
decode(_) ->
    error(badarg).

%% @doc Decode an HTTP structured field value by AO-Core structured type.
decode(Type, Value) when is_list(Type) ->
    decode(list_to_binary(Type), Value);
decode(Type, Value) when is_binary(Type) ->
    ?event_debug({decoding, {type, Type}, {value, {explicit, Value}}}),
    decode(
        binary_to_existing_atom(to_lower(Type), latin1),
        Value
    );
decode(integer, Value) ->
    {item, Number, _} = hb_structured_fields:parse_item(Value),
    true = is_integer(Number),
    Number;
decode(float, Value) ->
    binary_to_float(Value);
decode(atom, Value) ->
    {item, {_, AtomString}, _} =
        hb_structured_fields:parse_item(Value),
    atom(AtomString);
decode(list, Value) when is_binary(Value) ->
    lists:map(
        fun({item, {string, <<"(ao-type-", Rest/binary>>}, _}) ->
            [Type, Item] = binary:split(Rest, <<") ">>),
            decode(Type, Item);
           ({item, Item, _}) -> hb_structured_fields:from_bare_item(Item)
        end,
        hb_structured_fields:parse_list(iolist_to_binary(Value))
    );
decode(list, Value) when is_map(Value) ->
    message_to_ordered_list(Value);
decode(map, Value) ->
    hb_maps:from_list(
        lists:map(
            fun({Key, {item, Item, _}}) ->
                ?event({decoded_item, {explicit, Key}, Item}),
                {Key, hb_structured_fields:from_bare_item(Item)}
            end,
            hb_structured_fields:parse_dictionary(iolist_to_binary(Value))
        )
    );
decode(binary, Value) ->
    decode(Value);
decode(BinType, Value) when is_binary(BinType) ->
    decode(
        binary_to_existing_atom(to_lower(BinType), latin1),
        Value
    );
decode(OtherType, Value) ->
    ?event({unexpected_type, OtherType, Value}),
    throw({unexpected_type, OtherType, Value}).

%% @doc Safely encode a binary to URL safe base64.
safe_encode(Bin) when is_binary(Bin) ->
    encode(Bin);
safe_encode(Bin) ->
    Bin.

%% @doc Safely decode a URL safe base64 into a binary returning an ok or error
%% tuple.
safe_decode(E) ->
    try
        D = decode(E),
        {ok, D}
    catch
        _:_ -> {error, invalid}
    end.

%% @doc Determine whether a binary contains only unicode printable characters.
is_printable_string(Bin) when is_binary(Bin) ->
    case unicode:characters_to_binary(Bin) of
        {error, _, _} -> false;
        _ -> true
    end.

%% @doc Convert a binary to a hex string. Do not use this for anything other than
%% generating a lower-case, non-special character id. It should not become part of
%% the core protocol. We use b64u for efficient encoding.
to_hex(Bin) when is_binary(Bin) ->
    to_lower(
        iolist_to_binary(
            [io_lib:format("~2.16.0B", [X]) || X <- binary_to_list(Bin)]
        )
    ).

%% @doc Deep merge two maps, recursively merging nested maps.
deep_merge(Map1, Map2, Opts) when is_map(Map1), is_map(Map2) ->
    hb_maps:fold(
        fun(Key, Value2, AccMap) ->
            case deep_get(Key, AccMap, Opts) of
                Value1 when is_map(Value1), is_map(Value2) ->
                    % Both values are maps, recursively merge them
                    deep_set(Key, deep_merge(Value1, Value2, Opts), AccMap, Opts);
                _ ->
                    % Either the key doesn't exist in Map1 or at least one of 
                    % the values isn't a map. Simply use the value from Map2
                    deep_set(Key, Value2, AccMap, Opts)
            end
        end,
        Map1,
        Map2,
		Opts
    ).

%% @doc Set a deep value in a message by its path, _assuming all messages are
%% `device: message@1.0`_.
deep_set(_Path, undefined, Msg, _Opts) -> Msg;
deep_set(Path, Value, Msg, Opts) when not is_list(Path) ->
    deep_set(hb_path:term_to_path_parts(Path, Opts), Value, Msg, Opts);
deep_set(Path, Value, List, Opts) when is_list(List) ->
    % A set in a list gives a list while its keys stay numbered from 1.
    Set = deep_set(Path, Value, list_to_numbered_message(List), Opts),
    case is_ordered_list(Set, Opts) of
        true -> message_to_ordered_list(Set, Opts);
        false -> Set
    end;
deep_set([Key], unset, Msg, Opts) ->
    hb_maps:remove(Key, Msg, Opts);
deep_set([Key], Value, Msg, Opts) ->
    case hb_maps:get(Key, Msg, not_found, Opts) of
        ExistingMap when is_map(ExistingMap) andalso is_map(Value) ->
            % If both are maps, merge them
            Msg#{ Key => hb_maps:merge(ExistingMap, Value, Opts) };
        _ ->
            Msg#{ Key => Value }
    end;
deep_set([Key|Rest], Value, Map, Opts) ->
    SubMap =
        case hb_maps:get(Key, Map, #{}, Opts) of
            Existing when is_map(Existing); is_list(Existing) -> Existing;
            _ -> #{}
        end,
    hb_maps:put(Key, deep_set(Rest, Value, SubMap, Opts), Map, Opts).

%% @doc Get a deep value from a message.
deep_get(Path, Msg, Opts) -> deep_get(Path, Msg, not_found, Opts).
deep_get(Path, Msg, Default, Opts) when not is_list(Path) ->
    deep_get(hb_path:term_to_path_parts(Path, Opts), Msg, Default, Opts);
deep_get([Key], Msg, Default, Opts) ->
    case hb_maps:find(Key, Msg, Opts) of
        {ok, Value} -> Value;
        error -> Default
    end;
deep_get([Key|Rest], Msg, Default, Opts) ->
    case hb_maps:find(Key, Msg, Opts) of
        {ok, DeepMsg} when is_map(DeepMsg) ->
            deep_get(Rest, DeepMsg, Default, Opts);
        _ -> Default
    end.

%% @doc Find the target path to route for a request message.
find_target_path(Msg, Opts) ->
    case hb_maps:get(<<"route-path">>, Msg, not_found, Opts) of
        not_found ->
            ?event({find_target_path, {msg, Msg}, not_found}),
            case hb_maps:get(<<"path">>, Msg, no_path, Opts) of
                no_path -> no_path;
                Path -> {<<"path">>, Path}
            end;
        RoutePath ->
            {<<"route-path">>, RoutePath}
    end.

%% @doc Check if a message matches a given template.
%% Templates can be either:
%% - A map: Optional path regex match, then structural matching for remaining keys
%% - A binary regex: Matches against the message's target path
%% Returns true/false for map templates, or regex match result for binary templates.
template_matches(ToMatch, Template, Opts) when is_map(Template) ->
    case find_target_path(Template, Opts) of
        no_path ->
            template_message_match(ToMatch, Template, Opts);
        {TargetKey, Regex} ->
            template_regex_match(ToMatch, hb_ao:normalize_key(Regex), Opts) andalso
                template_message_match(
                    ToMatch,
                    hb_maps:remove(TargetKey, Template, Opts),
                    Opts
                )
    end;
template_matches(ToMatch, Regex, Opts) when is_binary(Regex) ->
    template_regex_match(ToMatch, Regex, Opts).

template_regex_match(ToMatch, Regex, Opts) ->
    case find_target_path(ToMatch, Opts) of
        no_path -> false;
        {_TargetKey, MsgPath} -> hb_path:regex_matches(MsgPath, Regex)
    end.

template_message_match(ToMatch, TemplateWithoutPath, Opts) ->
    case hb_message:match(TemplateWithoutPath, ToMatch, primary, Opts) of
        {mismatch, value, _Key, _Val1, _Val2} -> false;
        Match -> Match
    end.

%% @doc Label a list of elements with a number.
number(List) ->
    number(List, 1, []).

number([], _N, Acc) ->
    lists:reverse(Acc);
number([Item|Rest], N, Acc) ->
    number(Rest, N + 1, [{integer_to_binary(N), Item}|Acc]).

%% @doc Convert a list of elements to a map with numbered keys.
list_to_numbered_message(Msg) when is_map(Msg) ->
    case is_ordered_list(Msg, #{}) of
        true -> Msg;
        false ->
            throw({cannot_convert_to_numbered_message, Msg})
    end;
list_to_numbered_message(List) ->
    hb_maps:from_list(number(List)).

%% @doc Determine if the message given is an ordered list, starting from 1.
is_ordered_list(Msg, _Opts) when is_list(Msg) -> true;
is_ordered_list(Msg, Opts) ->
    is_ordered_list(maps:next(maps:iterator(hb_ao:normalize_keys(Msg, Opts))), 0, 0).
is_ordered_list(none, Count, Max) ->
    Count == Max;
is_ordered_list({Key, _Val, Iter}, Count, Max) ->
    case is_ordered_list_key(Key) of
        skip -> is_ordered_list(maps:next(Iter), Count, Max);
        false -> false;
        N -> is_ordered_list(maps:next(Iter), Count + 1, max(N, Max))
    end.

is_ordered_list_key(<<"commitments">>) -> skip;
is_ordered_list_key(<<"ao-types">>) -> skip;
is_ordered_list_key(Key) ->
    case hb_private:is_private(Key) of
        true -> skip;
        false ->
            try binary_to_integer(Key) of
                N when N >= 1 ->
                    case integer_to_binary(N) of
                        Key -> N;
                        _ -> false
                    end;
                _ ->
                    false
            catch _:_ -> false
            end
    end.

%% @doc Replace a key in a list with a new value.
list_replace(List, Key, Value) ->
    lists:foldr(
        fun(Elem, Acc) ->
            case Elem of
                Key when is_list(Value) -> Value ++ Acc;
                Key -> [Value | Acc];
                _ -> [Elem | Acc]
            end
        end,
        [],
        List
    ).

%% @doc Take a list and return a list of unique elements. The function is
%% order-preserving.
unique(List) ->
    {Unique, _} =
        lists:foldl(
            fun(Item, {Acc, Seen}) ->
                case maps:is_key(Item, Seen) of
                    true -> {Acc, Seen};
                    false -> {[Item | Acc], Seen#{ Item => true }}
                end
            end,
            {[], #{}},
            List
        ),
    lists:reverse(Unique).

%% @doc Returns the intersection of two lists, with stable ordering.
list_with(List1, List2) ->
    lists:filter(fun(Item) -> lists:member(Item, List2) end, List1).

%% @doc Remove all occurrences of all items in the first list from the second list.
list_without(List1, List2) ->
    lists:filter(fun(Item) -> not lists:member(Item, List1) end, List2).

%% @doc Take a message with numbered keys and convert it to a list of tuples
%% with the associated key as an integer. Optionally, it takes a standard
%% message of HyperBEAM runtime options.
message_to_ordered_list(Message) ->
    message_to_ordered_list(Message, #{}).
message_to_ordered_list(Message, _Opts) when ?IS_EMPTY_MESSAGE(Message) ->
    [];
message_to_ordered_list(List, _Opts) when is_list(List) ->
    List;
message_to_ordered_list(Message, Opts) ->
    NormMessage = hb_ao:normalize_keys(Message, Opts),
    Pairs = message_to_ordered_pairs(maps:next(maps:iterator(NormMessage)), []),
    message_to_ordered_list(NormMessage, lists:sort(Pairs), Opts).
message_to_ordered_list(_Message, [], _Opts) ->
    [];
message_to_ordered_list(Message, [{N, Key, MaybeValue}|Rest], Opts) ->
    message_to_ordered_list(Message, Rest, N, Key, MaybeValue, Opts, []).

message_to_ordered_pairs(none, Acc) ->
    Acc;
message_to_ordered_pairs({Key, Val, Iter}, Acc) ->
    Next = maps:next(Iter),
    case message_to_ordered_key(Key) of
        skip ->
            message_to_ordered_pairs(Next, Acc);
        N ->
            CanonicalKey = integer_to_binary(N),
            MaybeValue =
                case Key of
                    CanonicalKey -> Val;
                    _ -> lookup
                end,
            message_to_ordered_pairs(Next, [{N, CanonicalKey, MaybeValue}|Acc])
    end.

message_to_ordered_key(Key) ->
    case is_ordered_list_key(Key) of
        skip -> skip;
        _ -> int(Key)
    end.

message_to_ordered_list(Message, [{Next, NextKey, NextVal}|Rest], N, Key, MaybeValue, Opts, Acc)
        when Next == N + 1 ->
    Value = ordered_list_value(Key, MaybeValue, Message, Opts),
    message_to_ordered_list(Message, Rest, Next, NextKey, NextVal, Opts, [Value|Acc]);
message_to_ordered_list(Message, [{Next, NextKey, _NextVal}|_Rest], N, Key, MaybeValue, Opts, _Acc)
        when Next =/= N + 1 ->
    _ = ordered_list_value(Key, MaybeValue, Message, Opts),
    ExpectedKey = integer_to_binary(N + 1),
    throw({missing_key, {expected, ExpectedKey, {next, NextKey}, {message, Message}}});
message_to_ordered_list(Message, [], _N, Key, MaybeValue, Opts, Acc) ->
    Value = ordered_list_value(Key, MaybeValue, Message, Opts),
    lists:reverse([Value|Acc]).

ordered_list_value(Key, lookup, Message, Opts) ->
    case hb_maps:find(Key, Message, Opts#{ <<"hashpath">> => ignore }) of
        error ->
            throw(
                {missing_key,
                    {key, Key},
                    {message, Message}
                }
            );
        {ok, Value} -> Value
    end;
ordered_list_value(_Key, Value, _Message, Opts) when ?IS_LINK(Value) ->
    hb_cache:ensure_loaded(Value, Opts#{ <<"hashpath">> => ignore });
ordered_list_value(_Key, Value, _Message, _Opts) ->
    Value.

%% @doc Convert a message with numbered keys and others to a sorted list with only
%% the numbered values.
numbered_keys_to_list(Message, Opts) ->
    OnlyNumbered =
        hb_maps:filter(
            fun(Key, _Value) ->
                try int(hb_ao:normalize_key(Key)) of
                    IntKey when is_integer(IntKey) -> true;
                    _ -> false
                catch _:_ -> false
                end
            end,
            Message,
            Opts
        ),
    message_to_ordered_list(OnlyNumbered, Opts).

%% @doc Get the first element (the lowest integer key >= 1) of a numbered map.
%% Optionally, it takes a specifier of whether to return the key or the value,
%% as well as a standard map of HyperBEAM runtime options.
hd(Message) -> hd(Message, value).
hd(Message, ReturnType) ->
    hd(Message, ReturnType, #{ <<"error-strategy">> => throw }).
hd(Message, ReturnType, Opts) -> 
    hd(Message, hb_ao:keys(Message, Opts), 1, ReturnType, Opts).
hd(_Map, [], _Index, _ReturnType, #{ error_strategy := throw }) ->
    throw(no_integer_keys);
hd(_Map, [], _Index, _ReturnType, _Opts) -> undefined;
hd(Message, [Key|Rest], Index, ReturnType, Opts) ->
    case hb_ao:normalize_key(Key, Opts#{ <<"error-strategy">> => return }) of
        undefined ->
            hd(Message, Rest, Index + 1, ReturnType, Opts);
        Key ->
            case ReturnType of
                key -> Key;
                value -> hb_ao:resolve(Message, Key, #{})
            end
    end.

%% @doc Find the value associated with a key in parsed a JSON structure list.
find_value(Key, List) ->
    find_value(Key, List, undefined).
find_value(Key, Map, Default) ->
	find_value(Key, Map, Default, #{}).
find_value(Key, Map, Default, Opts) when is_map(Map) ->
    case hb_maps:find(Key, Map, Opts) of
        {ok, Value} -> Value;
        error -> Default
    end;
find_value(Key, List, Default, _Opts) ->
    case lists:keyfind(Key, 1, List) of
        {Key, Val} -> Val;
        false -> Default
    end.

%% @doc Remove the common prefix from two strings, returning the remainder of the
%% first string. This function also coerces lists to binaries where appropriate,
%% returning the type of the first argument.
remove_common(MainStr, SubStr) when is_binary(MainStr) and is_list(SubStr) ->
    remove_common(MainStr, list_to_binary(SubStr));
remove_common(MainStr, SubStr) when is_list(MainStr) and is_binary(SubStr) ->
    binary_to_list(remove_common(list_to_binary(MainStr), SubStr));
remove_common(<< X:8, Rest1/binary>>, << X:8, Rest2/binary>>) ->
    remove_common(Rest1, Rest2);
remove_common([X|Rest1], [X|Rest2]) ->
    remove_common(Rest1, Rest2);
remove_common([$/|Path], _) -> Path;
remove_common(Rest, _) -> Rest.

%% @doc Throw an exception if the Opts map has an `error_strategy' key with the
%% value `throw'. Otherwise, return the value.
maybe_throw(Val, Opts) ->
    case hb_ao:get(error_strategy, Opts) of
        throw -> throw(Val);
        _ -> Val
    end.

%% @doc Is the given module part of HyperBEAM?
is_hb_module(Atom) ->
    is_hb_module(Atom, hb_opts:get(stack_print_prefixes, [], #{})).
is_hb_module(Atom, Prefixes) when is_atom(Atom) ->
    is_hb_module(atom_to_list(Atom), Prefixes);
is_hb_module("hb_event" ++ _, _) ->
    % Explicitly exclude hb_event from the stack trace, as it is always included,
    % creating noise in the output.
    false;
is_hb_module(Str, Prefixes) ->
    case string:tokens(Str, "_") of
        [Pre|_] ->
            lists:member(Pre, Prefixes);
        _ ->
            false
    end.

%% @doc Get all loaded modules that are loaded and are part of HyperBEAM.
all_hb_modules() ->
    lists:filter(fun(Module) -> is_hb_module(Module) end, erlang:loaded()).

%%% Statistics

count(Item, List) ->
    length(lists:filter(fun(X) -> X == Item end, List)).

mean(List) ->
    lists:sum(List) / length(List).

stddev(List) ->
    math:sqrt(variance(List)).

variance(List) ->
    Mean = mean(List),
    lists:sum([ math:pow(X - Mean, 2) || X <- List ]) / length(List).

%% @doc Shuffle a list.
shuffle(List) ->
    [ Y || {_, Y} <- lists:sort([ {rand:uniform(), X} || X <- List]) ].

%% @doc Return a random element from a list, weighted by the values in the list.
weighted_random(List) ->
    TotalWeight = lists:sum([ Weight || {_, Weight} <- List ]),
    Normalized = [ {Item, Weight / TotalWeight} || {Item, Weight} <- List ],
    Shuffled = shuffle(Normalized),
    pick_weighted(Shuffled, rand:uniform()).

%% @doc Pick a random element from a list, weighted by the values in the list.
pick_weighted([], _) ->
    error(empty_list);
pick_weighted([{Item, Weight}|_Rest], Remaining) when Remaining < Weight ->
    Item;
pick_weighted([{_Item, Weight}|Rest], Remaining) ->
    pick_weighted(Rest, Remaining - Weight).

%% @doc Serialize the given list of addresses to a binary, using the structured
%% fields format.
strings_to_binary(List) when is_list(List) ->
    try
        iolist_to_binary(
            hb_structured_fields:list(
                [
                    {item, {string, hb_util:human_id(Addr)}, []}
                ||
                    Addr <- List
                ]
            )
        )
    catch
        _:_ ->
            error({cannot_parse_list, List})
    end.

%% @doc Parse a list from a binary. First attempts to parse the binary as a
%% structured-fields list, and if that fails, it attempts to parse the list as
%% a comma-separated value, stripping quotes and whitespace.
binary_to_strings(List) when is_list(List) ->
    % If the argument is already a list, return it.
    List;
binary_to_strings(Bin) when is_binary(Bin) ->
    try 
        Res = lists:map(
            fun({item, {string, Item}, []}) ->
                Item
            end,
            hb_structured_fields:parse_list(Bin)
        ),
        Res
    catch
        _:_ ->
        try
            lists:map(
                fun(Part) -> unquote(string:trim(Part)) end,
                split_depth_string_aware($,, Bin)
            )
        catch
            _:_ ->
                error({cannot_parse_list, Bin})
        end
    end.

%% @doc Unquote a binary string. A string that does not both start and end
%% with a quote is returned as it is.
unquote(Bin = <<"\"", Inner/binary>>) when byte_size(Inner) > 0 ->
    case binary:last(Inner) of
        $" -> binary:part(Inner, 0, byte_size(Inner) - 1);
        _ -> Bin
    end;
unquote(Bin) -> Bin.

%% @doc Extract all of the parts from the binary, given (a list of) separators.
split_depth_string_aware(_Sep, <<>>) -> [];
split_depth_string_aware(Sep, Bin) ->
    {_MatchedSep, Part, Rest} = split_depth_string_aware_single(Sep, Bin),
    [Part | split_depth_string_aware(Sep, Rest)].

%% @doc Parse a binary, extracting a part until a separator is found, while
%% honoring nesting characters.
split_depth_string_aware_single(Sep, Bin) when not is_list(Sep) ->
    split_depth_string_aware_single([Sep], Bin);
split_depth_string_aware_single(Seps, Bin) ->
    split_depth_string_aware_single(Seps, Bin, 0, <<>>).
split_depth_string_aware_single(_Seps, <<>>, _Depth, CurrAcc) ->
    {no_match, CurrAcc, <<>>};
split_depth_string_aware_single(Seps, << $\", Rest/binary>>, Depth, CurrAcc) ->
    {QuotedStr, AfterStr} = split_escaped_single($\", Rest),
    split_depth_string_aware_single(
        Seps,
        AfterStr,
        Depth,
        << CurrAcc/binary, "\"", QuotedStr/binary, "\"">>
    );
split_depth_string_aware_single(Seps, << $\(, Rest/binary>>, Depth, CurrAcc) ->
    %% Increase depth
    split_depth_string_aware_single(Seps, Rest, Depth + 1, << CurrAcc/binary, "(" >>);
split_depth_string_aware_single(Seps, << $\), Rest/binary>>, Depth, Acc) when Depth > 0 ->
    %% Decrease depth
    split_depth_string_aware_single(Seps, Rest, Depth - 1, << Acc/binary, ")">>);
split_depth_string_aware_single(Seps, <<C:8/integer, Rest/binary>>, Depth, CurrAcc) ->
    case Depth == 0 andalso lists:member(C, Seps) of
        true -> {C, CurrAcc, Rest};
        false ->
            split_depth_string_aware_single(
                Seps,
                Rest,
                Depth,
                << CurrAcc/binary, C:8/integer >>
            )
    end.

%% @doc Read a binary until a separator is found without a preceding backslash.
split_escaped_single(Sep, Bin) ->
    split_escaped_single(Sep, Bin, []).
split_escaped_single(_Sep, <<>>, Acc) ->
    {hb_util:bin(lists:reverse(Acc)), <<>>};
split_escaped_single(Sep, <<"\\", Char:8/integer, Rest/binary>>, Acc) ->
    split_escaped_single(Sep, Rest, [Char, $\\ | Acc]);
split_escaped_single(Sep, <<Sep:8/integer, Rest/binary>>, Acc) ->
    {hb_util:bin(lists:reverse(Acc)), Rest};
split_escaped_single(Sep, <<C:8/integer, Rest/binary>>, Acc) ->
    split_escaped_single(Sep, Rest, [C | Acc]).

%% @doc Force that a binary is either empty or the given number of bytes.
check_size(Bin, {range, Start, End}) ->
    check_type(Bin, binary)
        andalso byte_size(Bin) >= Start
        andalso byte_size(Bin) =< End;
check_size(Bin, Sizes) ->
    check_type(Bin, binary)
        andalso lists:member(byte_size(Bin), Sizes).

check_value(Value, ExpectedValues) ->
    lists:member(Value, ExpectedValues).

%% @doc Ensure that a value is of the given type.
check_type(Value, binary) -> is_binary(Value);
check_type(Value, integer) -> is_integer(Value);
check_type(Value, list) -> is_list(Value);
check_type(Value, map) -> is_map(Value);
check_type(Value, tx) -> is_record(Value, tx);
check_type(Value, message) ->
    is_record(Value, tx) or is_map(Value) or is_list(Value);
check_type(_Value, _) -> false.

%% @doc Throw an error if the given value is not ok.
ok_or_throw(_, true, _) -> true;
ok_or_throw(_TX, false, Error) ->
    throw(Error).

%% @doc List the loaded atoms in the Erlang VM.
all_atoms() ->
    [
        atom_from_int(N)
    ||
        N <- lists:seq(0, erlang:system_info(atom_count) - 1)
    ].

%% @doc Find the atom with the given integer reference.
atom_from_int(Int) ->
    binary_to_term(<<131,75,Int:24>>).

%% @doc Check if a given binary is already an atom.
binary_is_atom(X) ->
    lists:member(X, lists:map(fun hb_util:bin/1, all_atoms())).

%% @doc Base58 encode.
base58_encode(<<0, Rest/binary>>) ->
    Encoded = base58_encode(Rest),
    <<$1, Encoded/binary>>;
base58_encode(Bin) when is_binary(Bin) ->
    base58_encode_int(binary:decode_unsigned(Bin)).

base58_encode_int(0) ->
    <<>>;
base58_encode_int(N) ->
    Rem = N rem 58,
    Char = binary:at(?BASE58_ALPHABET, Rem),
    Rest = base58_encode_int(N div 58),
    <<Rest/binary, Char>>.

%% @doc Decode a base58 binary, as `base58_encode/1' encodes it. Returns
%% `error' for a binary with a character that is not in the alphabet.
base58_decode(<<$1, Rest/binary>>) ->
    maybe
        {ok, Decoded} ?= base58_decode(Rest),
        {ok, <<0, Decoded/binary>>}
    end;
base58_decode(Bin) when is_binary(Bin) ->
    base58_decode_int(Bin, 0).

base58_decode_int(<<>>, 0) ->
    {ok, <<>>};
base58_decode_int(<<>>, N) ->
    {ok, binary:encode_unsigned(N)};
base58_decode_int(<<Char, Rest/binary>>, N) ->
    case binary:match(?BASE58_ALPHABET, <<Char>>) of
        {Digit, 1} -> base58_decode_int(Rest, N * 58 + Digit);
        nomatch -> error
    end.

%% @doc Convert an atom with underscope to dashed binary form.
atom_to_dashed_binary(Key) when is_atom(Key) ->
    hb_util_string:dash_chars(atom_to_binary(Key)).

%% Tests

atom_to_dashed_binary_test_parallel() ->
    ?assertEqual(atom_to_dashed_binary(atom_1), <<"atom-1">>).

%% @doc Every atom of the VM is listed.
all_atoms_test() ->
    Count = erlang:system_info(atom_count),
    ?assert(length(all_atoms()) >= Count).

%% @doc Setting a deep key over a path that contains a literal replaces the
%% literal with a message. Getting a deep key over that path returns the
%% default.
deep_literal_test() ->
    ?assertEqual(
        #{ <<"a">> => #{ <<"b">> => 2 } },
        deep_set([<<"a">>, <<"b">>], 2, #{ <<"a">> => 1 }, #{})
    ),
    ?assertEqual(
        not_found,
        deep_get([<<"a">>, <<"b">>], #{ <<"a">> => 1 }, #{})
    ).

message_to_ordered_list_metadata_test() ->
    Msg = #{
        <<"1">> => one,
        <<"2">> => two,
        <<"ao-types">> => #{},
        <<"commitments">> => #{},
        <<"priv">> => #{ <<"state">> => ignored }
    },
    ?assertEqual([one, two], message_to_ordered_list(Msg)).

%% `to_lower/1' must remain byte-for-byte equivalent to `string:lowercase',
%% including the `badarg' throw on invalid UTF-8.
to_lower_equivalence_test_parallel() ->
    Throws = fun(F) -> try F(), false catch error:_ -> true end end,
    Valid = [<<"Content-Type">>, <<"slot">>, <<"ALLCAPS-123">>, <<>>,
             <<"Größe"/utf8>>, <<"ÀÉÎ"/utf8>>],
    [ ?assertEqual(string:lowercase(V), to_lower(V)) || V <- Valid ],
    % invalid UTF-8: both string:lowercase and to_lower must throw
    Invalid = [<<255>>, <<"AB", 200>>, <<200, 201, 202>>],
    [ ?assertEqual(Throws(fun() -> string:lowercase(I) end),
                   Throws(fun() -> to_lower(I) end)) || I <- Invalid ],
    [ ?assert(Throws(fun() -> to_lower(I) end)) || I <- Invalid ].
