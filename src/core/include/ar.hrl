
%% Maximum size of a single data chunk, in bytes.
-define(DATA_CHUNK_SIZE, (256 * 1024)).

%% The size of data chunk hashes, in bytes.
-define(CHUNK_ID_HASH_SIZE, 32).

-define(NOTE_SIZE, 32).

-define(DEFAULT_SIG, << 0:4096 >>).
-define(DEFAULT_ID, << 0:256 >>).
-define(DEFAULT_OWNER, << 0:4096 >>).
-define(DEFAULT_DATA, <<>>).
-define(DEFAULT_ANCHOR, <<>>).
-define(DEFAULT_TARGET, <<>>).
-define(DEFAULT_DATA_ROOT, <<>>).
-define(DEFAULT_DATA_SIZE, 0).
-define(DEFAULT_QUANTITY, 0).
-define(DEFAULT_REWARD, 0).

-define(MAX_TAG_COUNT, 128).
-define(MAX_TAG_NAME_SIZE, 1024).
-define(MAX_TAG_VALUE_SIZE, 3072).

%% Winstons per AR.
-define(WINSTON_PER_AR, 1000000000000).

%% A macro to convert AR into Winstons.
-define(AR(AR), (?WINSTON_PER_AR * AR)).

%% @doc A transaction.
-record(tx, {
    %% 1 or 2 or ans104.
    format = ans104,
    %% The transaction identifier.
    id = ?DEFAULT_ID,
    unsigned_id = ?DEFAULT_ID,
    %% Either the identifier of the previous transaction from
    %% the same wallet or the identifier of one of the
    %% last ?MAX_TX_ANCHOR_DEPTH blocks.
    anchor = ?DEFAULT_ANCHOR,
    %% The public key the transaction is signed with.
    owner =	?DEFAULT_OWNER,
    %% The owner address. Used as a cache to avoid recomputing it, not serialized.
    owner_address = not_set,
    %% A list of arbitrary key-value pairs. Keys and values are binaries.
    tags = [],
    %% The Avro form of the tags of an ANS-104 item (`ar_bundles_avro'): empty
    %% when they are in the form that `ar_bundles_avro:encode/1' gives.
    avro_form = <<>>,
    %% The address of the recipient, if any. The SHA2-256 hash of the public key.
    target = ?DEFAULT_TARGET,
    %% The amount of Winstons to send to the recipient, if any.
    quantity = ?DEFAULT_QUANTITY,
    %% The data to upload, if any. For v2 transactions, the field is optional - a fee
    %% is charged based on the "data_size" field, data itself may be uploaded any time
    %% later in chunks.
    data = ?DEFAULT_DATA,
    manifest = undefined,
    %% Size in bytes of the transaction data.
    data_size = ?DEFAULT_DATA_SIZE,
    %% Deprecated. Not used, not gossiped.
    data_tree = [],
    %% The Merkle root of the Merkle tree of data chunks.
    data_root = ?DEFAULT_DATA_ROOT,
    %% The signature.
    signature = ?DEFAULT_SIG,
    %% The fee in Winstons.
    reward = ?DEFAULT_REWARD,

    %% The code for the denomination of AR in base units.
    %%
    %% 1 corresponds to the original denomination of 1^12 base units.
    %% Every time the available supply falls below ?REDENOMINATION_THRESHOLD,
    %% the denomination is multiplied by 1000, the code is incremented.
    %%
    %% 0 is the default denomination code. It is treated as the denomination code of the
    %% current block. We do NOT default to 1 because we want to distinguish between the
    %% transactions with the explicitly assigned denomination (the denomination then becomes
    %% a part of the signature preimage) and transactions signed the way they were signed
    %% before the upgrade. The motivation is to keep supporting legacy client libraries after
    %% redenominations and at the same time protect users from an attack where
    %% a post-redenomination transaction is included in a pre-redenomination block. The attack
    %% is prevented by forbidding inclusion of transactions with denomination=0 in the 100
    %% blocks preceding the redenomination block.
    %%
    %% Transaction denomination code must not exceed the block's denomination code.
    denomination = 0,

    %% The type of signature this transaction was signed with. A system field,
    %% not used by the protocol yet.
    signature_type = {rsa, 65537}
}).

%% The hashing algorithm used to calculate wallet addresses.
-define(HASH_ALG, sha256).

-define(RSA_SIGN_ALG, rsa).
-define(RSA_SIGN_TYPE, <<"rsa-pss-sha256">>).
-define(RSA_PRIV_KEY_SZ, 4096).
-define(RSA_KEY_TYPE, {?RSA_SIGN_ALG, 65537}).

-define(ECDSA_SIGN_ALG, ecdsa).
-define(ECDSA_SIGN_TYPE, <<"ecdsa-secp256k1-sha256">>).
-define(ECDSA_TYPE_BYTE, <<2>>).
-define(ECDSA_KEY_TYPE, {?ECDSA_SIGN_ALG, secp256k1}).

-define(EDDSA_SIGN_ALG, eddsa).
-define(EDDSA_SIGN_TYPE, <<"ed25519-sha512">>).
-define(EDDSA_TYPE_BYTE, <<3>>).
-define(EDDSA_KEY_TYPE, {?EDDSA_SIGN_ALG, ed25519}).

-define(MLDSA65_SIGN_TYPE, <<"ml-dsa-65">>).
-define(MLDSA65_PUBLIC_SIZE, 1952).
-define(MLDSA65_SIGNATURE_SIZE, 3309).

-define(SOLANA_SIGN_ALG, solana).
-define(SOLANA_SIGN_TYPE, <<"solana">>).
-define(SOLANA_TYPE_BYTE, <<4>>).
-define(SOLANA_KEY_TYPE, solana).
%% The CAIP-2 reference of Solana mainnet: the first 32 characters of the
%% base58 hash of the network's genesis block,
%% `5eykt4UsFv8P8NJdTREpY1vzqKqZKvdpKuc147dw2N9d'.
-define(SOLANA_MAINNET, <<"5eykt4UsFv8P8NJdTREpY1vzqKqZKvdp">>).

-define(ETHEREUM_SIGN_ALG, ethereum).
-define(ETHEREUM_SIGN_TYPE, <<"ethereum">>).
-define(ETHEREUM_TYPE_BYTE, <<3>>).
-define(ETHEREUM_KEY_TYPE, ethereum).

-define(TYPED_ETHEREUM_SIGN_ALG, typed_ethereum).
-define(TYPED_ETHEREUM_SIGN_TYPE, <<"typed_ethereum">>).
-define(TYPED_ETHEREUM_TYPE_BYTE, <<7>>).
-define(TYPED_ETHEREUM_KEY_TYPE, typed_ethereum).

%% The default key type used by transactions that do not specify a signature type.
-define(DEFAULT_KEY_TYPE, ?RSA_KEY_TYPE).

-define(BUNDLE_TAGS, [
    {<<"bundle-format">>, <<"binary">>},
    {<<"bundle-version">>, <<"2.0.0">>}
]).

-define(BUNDLE_KEYS, [
    <<"bundle-format">>, <<"bundle-version">>, <<"bundle-map">>]).

%% The threshold was determined on the mainnet at the 2.5 fork block. The chunks
%% submitted after the threshold must adhere to stricter validation rules.
%% This offset is about half way through partition 8
-define(STRICT_DATA_SPLIT_THRESHOLD, 30_607_159_107_830).
