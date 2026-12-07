# Using a shared bundler

A node posts its ANS-104 items to the bundlers in `bundler_ans104`. Any
HyperBEAM node running `~bundler@1.0` can be one of them. A bundler that
keeps balances (`bundler-accept: funded`) is paid in AR, from a balance you
top up.

## 1. Point your node at it

List the bundlers in order. Keep a free or open one last:

```json
"bundler_ans104": [
  "https://bundler.example",
  "https://up.arweave.net:443"
]
```

Each item goes to the first bundler that takes it. A bundler that refuses it
(`402` for an empty balance, say) or cannot be reached hands it to the next,
so an empty balance never stops uploads. A single URL still works as before.

## 2. Read the terms and your balance

Your node signs the request that carries each item, so the balance that pays
is your node's wallet, not the item signer's.

```bash
curl -s -H 'accept: application/json' \
  "https://bundler.example/~bundler@1.0/balance?address=<your node address>"
```

The reply gives:
- `balance`: winston;
- `wallet`: where deposits go;
- `credit-tag`: the tag that names who is credited;
- `fee-percent`: the share of each deposit the operator keeps;
- `confirmations`: how deep a deposit must be mined;
- `chunk-price`: winston per 256 KiB.

Without `address` you get the terms alone.

## 3. Top up

A deposit is an Arweave transfer to `wallet`. It credits the amount less the
fee, once it is mined `confirmations` deep. The bundler checks every 5
minutes.

The deposit credits the address in its `Bundler-Credit` tag. With no such
tag, it credits the wallet that sent it. Turbo's
`Turbo-Credit-Destination-Address` tag works too.

To be credited without waiting for the next check, post the transfer's ID
once it is mined:

```bash
curl -s -X POST -H 'content-type: application/json' -d '{"tx_id":"<transfer id>"}' \
  https://bundler.example/~bundler@1.0/turbo-account
```

The reply is 202 while the transfer is not yet deep enough and 200 once it
is credited. Posting it again credits nothing more.

### From your node, with its own wallet

`POST /~bundler@1.0/topup` on **your** node sends the transfer from the
node's wallet, so the key never leaves the machine. It spends your AR, so the
node takes it only when the request is signed by the node's `operator` (by
default the node's own key) and the signature covers:

| Key | Value |
|---|---|
| `type` | `bundler-topup` |
| `amount` | winston, a whole number |
| `from` | your node's wallet address. A copy sent to another of your nodes moves nothing. |
| `created` | a time later than your last top-up's, e.g. Unix milliseconds. A copy sent again moves nothing. |
| `bundler` (optional) | the bundler's URL. Defaults to the first entry in `bundler_ans104`. |
| `wallet` (optional) | the bundler wallet you expect. If the bundler names another, the top-up is refused. |
| `for` (optional) | the address to credit. Defaults to the node's address. |

Unsigned keys are ignored. From the node's remote console:

```erlang
Operator = ar_wallet:load_keyfile("/path/to/operator-key.json"),
Node = hb_util:human_id(ar_wallet:to_address(hb:wallet())),
hb_http:post(<<"http://127.0.0.1:8734">>,
    hb_message:commit(#{
        <<"path">> => <<"/~bundler@1.0/topup">>,
        <<"type">> => <<"bundler-topup">>,
        <<"amount">> => <<"500000000000">>,   % 0.5 AR
        <<"from">> => Node,
        <<"created">> => integer_to_binary(os:system_time(millisecond))
    }, #{ <<"priv-wallet">> => Operator }),
    #{}).
```

The reply gives the `transfer` ID, the `wallet`, the `amount`, the network
`reward`, and the winston it `credits` once mined.

## 4. Check

- `GET /~bundler@1.0/balance?address=<you>`: your balance falls as items are
  taken.
- `GET /~bundler@1.0/spend`: every payer's balance and bytes today, and the
  bundler's fee and total owed.

## Turbo SDK clients

Turbo's SDK always calls `<url>/v1/...`. A bundler node serves it through
four keys, mapped by its proxy:

```nginx
# Turbo-compatible paths on a bundler node (in its server block; `hb' is
# the node's upstream).
location ~ ^/(v1/)?tx(/[^/]+)?$ {
    limit_except POST { deny all; }
    proxy_set_header Content-Type application/ans104;
    rewrite ^ /~bundler@1.0/turbo-tx break;
    proxy_pass http://hb;
}
location = /v1/account/balance/arweave {
    rewrite ^ /~bundler@1.0/turbo-account break;   # keeps ?address=
    proxy_pass http://hb;
}
location ~ ^/v1/price/(bytes|arweave)/\d+$ {
    rewrite ^/v1/price/bytes/(\d+)$ /~bundler@1.0/turbo-price?bytes=$1 break;
    rewrite ^/v1/price/arweave/(\d+)$ /~bundler@1.0/turbo-price?winston=$1 break;
    proxy_pass http://hb;
}
location = /v1/info {
    rewrite ^ /~bundler@1.0/turbo-info break;
    proxy_pass http://hb;
}
```

```ts
TurboFactory.authenticated({
  privateKey: jwk,
  uploadServiceConfig:  { url: 'https://bundler.example' },
  paymentServiceConfig: { url: 'https://bundler.example' },
  gatewayUrl: 'https://arweave.net',
});
```

What works: uploads up to 10 MiB, `getBalance`, `getUploadCosts`, and
`topUpWithTokens` with `token: 'arweave'`. What differs from Turbo:
- **Units.** A winc here is one winston of balance. Turbo's credits are its
  own unit.
- **Large uploads.** Chunked uploads are not served: pass
  `chunkingMode: 'disabled'` for items over 10 MiB.
- **Receipts are not signed.** The SDK does not check them.
- **Prices.** `getUploadCosts` prices the data bytes. An upload is charged
  for the whole item, headers included.

## Running a bundler

The settings that make a node a bundler for others:

| Option | Default | |
|---|---|---|
| `bundler-accept` | `anyone` | `anyone` takes every item at the node's cost, with no balances. `funded` takes an item only from a payer with a balance. |
| `bundler-key-location` | the node's key | keyfile of the wallet that signs and pays for bundles, and receives deposits |
| `bundler-fee-percent` | 0 | share of each deposit the operator keeps, 0-99 |
| `bundler-credit-confirmations` | 3 | depth before a deposit credits |
| `bundler-credit-poll-ms` | 300000 | how often deposits are read |
| `bundler-credit-gateway` | `https://arweave.net` | where deposits are read |
| `bundler-max-bundle-dispatch-delay` | 30000 | the longest an item waits for its bundle |
| `bundler-max-size`, `bundler-max-items` | 100 MB, 1000 | when a bundle goes early |

Under `funded`, an item is charged to the signer of the request that carries
it (a node posting its users' items) when that request is signed, and to the
item's own signer otherwise. The charge is the item's share of 256 KiB chunks
at the network price.
