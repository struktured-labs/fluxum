# LCX Liberty DEX Integration

Client, `Exchange_intf.S` market-data adapter and command line for
[LCX Liberty DEX](https://dex.lcx.com/docs), an EVM DEX aggregator.

- **API**: `https://swap-api.lcx.com` (`LCX_API_URL` overrides it)
- **Authentication**: `LCX_API_KEY`, sent as a bearer token. Only `/health` and
  `/ready` work without it.
- **Rate limits**: per plan; the free one allows 5 requests a second, with a
  burst of 10. That fits token and price pages; quotes, builds, allowance and
  permit calls can cost more than one request from the same budget, so ten
  quotes in a row may be refused with `RATE_LIMITED` before the tenth. See
  "A request is charged by what it cost" at https://dex.lcx.com/docs/rate-limits.
- **Wallets**: never touched. Swap and build calls return unsigned transactions.
  `POST /v1/submit`, which broadcasts a signed one, is left out on purpose.

## Library

```ocaml
module Rest = Lcx_liberty.Rest

let cfg = Lcx_liberty.Cfg.of_chain_id 8453

let quote ~token_in ~token_out =
  Rest.quote cfg ~token_in ~token_out ~sell:(Rest.Sell.Human "1") ()
```

- The zero address stands for the native coin, except on a chain whose
  `nativeIsToken` is set.
- A Uniswap v4 hop has `pool = None` and a `poolId`: v4 pools have no address.
  `Rest.Types.hop_pool` returns whichever identifies the pool.
- `transaction.call` is `None` where LCX has no router deployed.
- `Rest.all_tokens` follows the pages and says whether it reached the end.
  `Fluxum_adapter.Adapter.create ?max_symbols` bounds `get_symbols` the same way
  (2,000 by default; LCX indexes over 100,000 tokens on Ethereum).

Errors are polymorphic variants that keep LCX's code and message:

| Error | Meaning | Normalized to |
|-------|---------|---------------|
| `` `Missing_api_key `` | no key, or a blank one; nothing was sent | `Auth_failed` |
| `` `Unauthorized `` | key refused, including by IP or origin | `Auth_failed` |
| `` `Api `` | any other refusal, with typed `details` such as `maxAmountIn` | `Rate_limited` or `Exchange_specific` |
| `` `Timeout `` | no full response within `Cfg.S.timeout` (20 s by default) | `Exchange_specific` |
| `` `Network `` | connection failure | `Transport` |
| `` `Http ``, `` `Json_parse `` | a response that is not LCX's JSON | `Exchange_specific` |

## Command line

`fluxum lcx-liberty <command>`. Add `--json` for the decoded response, without
fields that are null or at their default. Failures print to stderr and exit 1.

| Command | Endpoint |
|---------|----------|
| `health`, `ready` | `GET /health`, `GET /ready` |
| `chains`, `venues`, `stats` | `GET /v1/chains`, `/v1/venues`, `/v1/stats` |
| `usage`, `plans` | `GET /v1/usage`, `/v1/plans` |
| `tokens` | `GET /v1/tokens` (`--search`, `--offset`, `--limit`, or `--all MAX`) |
| `price`, `prices`, `price-history` | `GET /v1/price`, `POST /v1/prices`, `GET /v1/price/history` |
| `allowance`, `permit` | `GET /v1/allowance`, `POST /v1/permit` |
| `quote`, `swap`, `build` | `POST /v1/quote`, `/v1/swap`, `/v1/build` |
| `cross-quote`, `cross-build` | `POST /v1/quote`, `/v1/build` across chains |
| `bridge transfers`, `transfer`, `health` | `GET /v1/bridge/transfers`, `/{id}`, `/v1/bridge/health` |
| `multi quote`, `build` | `POST /v1/multi/quote`, `/v1/multi/build` |
| `multi corridors`, `xquote`, `xbuild` | `GET /v1/multi/xcorridors`, `POST /v1/multi/xquote`, `/xbuild` |
| `stablecoin coins`, `quote`, `swap` | `GET /v1/stablecoins/coins`, `POST /quote`, `/swap` |
| `rwa assets`, `quote`, `swap` | `GET /v1/rwa/assets`, `POST /quote`, `/swap` |
| `swaps`, `swaps-health` | `GET /v1/swaps`, `/v1/swaps/health` |

```bash
fluxum lcx-liberty quote --token-in 0x0000000000000000000000000000000000000000 \
  --token-out 0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48 --amount 1
```

A cross-chain build is recorded by LCX as a transfer intent for the recipient,
even if it is never sent. It then expires.

## Tests

```bash
dune build @lib/exchange/lcx_liberty/runtest
```

They need no key and no internet: decoders run on captured responses, the
client and command line against a server on localhost.
