(* LCX Liberty DEX adapter unit tests.

   No network, no API key: every response here is a hand-written sample built
   from the fields LCX documents for /v1/quote, /v1/swap, /v1/tokens and
   /v1/chains (dex.lcx.com/docs, lcx-liberty-sdk 1.10.1 types). *)

open Core
module Rest = Lcx_liberty.Rest
module Adapter = Lcx_liberty.Fluxum_adapter.Adapter

let tests_run = ref 0
let tests_passed = ref 0
let tests_failed = ref 0

let check cond msg =
  incr tests_run;
  match cond with
  | true ->
    incr tests_passed;
    printf "  ✓ %s\n" msg
  | false ->
    incr tests_failed;
    printf "  ✗ FAIL: %s\n" msg

let check_float ?(tolerance = 1e-6) expected actual msg =
  check
    Float.(abs (expected - actual) <= tolerance)
    (sprintf "%s (expected %.8f, got %.8f)" msg expected actual)

let ok_or_fail ~msg = function
  | Ok v -> Some v
  | Error e ->
    check false (sprintf "%s: %s" msg e);
    None

let rest_error_to_string = Rest.Error.to_string

(* ============================================================ *)
(* Sample responses *)
(* ============================================================ *)

let weth = "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2"
let usdc = "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"

(* 1 WETH -> USDC, split 60/40 across two pools *)
let quote_json =
  {|{
  "quoteId": "q_1_2_1785331092",
  "chainId": 1,
  "input": { "token": "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2", "amount": "1000000000000000000", "decimals": 18 },
  "output": { "token": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48", "amount": "3421870000", "minimumAmount": "3404760650", "decimals": 6 },
  "fee": { "amount": "0", "bps": 0, "grossAmount": "3421870000", "integrator": "", "integratorSource": "none", "token": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48", "usd": 0 },
  "priceImpactPct": 0.185,
  "usdValueIn": 3428.2,
  "usdValueOut": 3421.87,
  "gasEstimateWei": "2400000000000000",
  "gasFeeUSD": 8.21,
  "blockNumber": 21876543,
  "createdAt": 1785331092,
  "expiresAt": 1785331212,
  "slippageBps": 50,
  "routes": [
    { "amountIn": "600000000000000000", "amountOut": "2053200000",
      "hops": [ { "pool": "0x88e6A0c2dDD26FEEb64F039a2c41296FcB3f5640", "dex": "uniswap-v3", "family": "v3",
                  "tokenIn": "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2", "tokenOut": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48",
                  "tokenInSymbol": "WETH", "tokenOutSymbol": "USDC", "tokenInDecimals": 18, "tokenOutDecimals": 6 } ] },
    { "amountIn": "400000000000000000", "amountOut": "1368670000",
      "hops": [ { "pool": "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc", "dex": "uniswap-v2", "family": "v2",
                  "tokenIn": "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2", "tokenOut": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48",
                  "tokenInSymbol": "WETH", "tokenOutSymbol": "USDC", "tokenInDecimals": 18, "tokenOutDecimals": 6 } ] }
  ],
  "venues": ["uniswap-v3", "uniswap-v2"],
  "spender": "0x1111111111111111111111111111111111111111",
  "stale": false,
  "nativeIn": false,
  "nativeOut": false,
  "otcRecommended": false
}|}

let envelope data = sprintf {|{"success": true, "data": %s}|} data
let quote_body = envelope (sprintf {|{"quote": %s}|} quote_json)

(* The reverse leg for a synthetic book: 3421.87 USDC back to 0.99 WETH *)
let reverse_quote_json =
  {|{
  "quoteId": "q_1_2_1785331093", "chainId": 1,
  "input": { "token": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48", "amount": "3421870000", "decimals": 6 },
  "output": { "token": "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2", "amount": "990000000000000000", "minimumAmount": "985050000000000000", "decimals": 18 },
  "priceImpactPct": null, "gasEstimateWei": null, "gasFeeUSD": null,
  "blockNumber": 21876543, "createdAt": 1785331093, "expiresAt": 1785331213, "slippageBps": 50,
  "routes": [], "venues": [], "spender": null, "stale": true,
  "nativeIn": false, "nativeOut": false, "otcRecommended": false,
  "usdValueIn": null, "usdValueOut": null
}|}

(* Older deployment: no decimals, no fee, nulls where the oracle can't price *)
let minimal_quote_json =
  {|{
  "quoteId": "q_min", "chainId": 8453,
  "input": { "token": "0x0000000000000000000000000000000000000000", "amount": "5000" },
  "output": { "token": "0xdead", "amount": "7", "minimumAmount": "6", "decimals": null },
  "priceImpactPct": null, "gasEstimateWei": null, "gasFeeUSD": null,
  "blockNumber": 1, "createdAt": 10, "expiresAt": 130
}|}

let swap_body =
  envelope
    (sprintf
       {|{"quote": %s,
          "transaction": { "to": "0x1111111111111111111111111111111111111111",
                           "data": "0xdeadbeef", "value": "0", "chainId": 1,
                           "deadline": "1785331392", "minAmountOut": "3404760650",
                           "routerDeployed": true },
          "permitData": null,
          "to": "0x1111111111111111111111111111111111111111", "data": "0xdeadbeef", "value": "0"}|}
       quote_json)

let tokens_body =
  envelope
    {|{"tokens": [
         {"address": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48", "symbol": "USDC", "name": "USD Coin",
          "decimals": 6, "chainId": 1, "logo": null, "listed": true, "cgListed": true, "verified": true,
          "thinLiquidity": false, "poolCount": 4211, "depthUsd": 1.2e9},
         {"address": "0xfake", "symbol": "USDC", "name": "Fake USDC", "decimals": 6, "chainId": 1,
          "listed": false, "poolCount": 1}],
       "offset": 0, "limit": 60, "requestedLimit": null, "hasMore": true, "nextOffset": 60}|}

let chains_body =
  envelope
    {|{"chains": [
         {"chainId": 1, "key": "ethereum", "name": "Ethereum", "nativeSymbol": "ETH", "available": true, "ageSeconds": 4},
         {"chainId": 8453, "key": "base", "name": "Base", "nativeSymbol": "ETH", "available": false, "ageSeconds": null,
          "unavailableReason": "head_stalled"}]}|}

let parse_quote_exn body =
  match Rest.decode_response ~status:200 ~body with
  | Error e -> failwithf "decode failed: %s" (rest_error_to_string e) ()
  | Ok data ->
    (match Rest.parse_quote_response data with
     | Ok r -> r.quote
     | Error e -> failwithf "parse failed: %s" (rest_error_to_string e) ())

let parse_bare_quote_exn json =
  match Rest.Types.quote_of_yojson (Yojson.Safe.from_string json) with
  | Ok q -> q
  | Error e -> failwithf "parse failed: %s" e ()

(* ============================================================ *)
(* Envelope *)
(* ============================================================ *)

let test_envelope () =
  printf "\n[Envelope] success and failure shapes\n";
  (match Rest.decode_response ~status:200 ~body:(envelope {|{"x": 1}|}) with
   | Ok (`Assoc [("x", `Int 1)]) -> check true "success:true returns data"
   | Ok _ | Error _ -> check false "success:true returns data");
  (match
     Rest.decode_response
       ~status:200
       ~body:{|{"success": false, "code": "no_route", "message": "No route found for this pair at this size."}|}
   with
   | Error (`Api {Rest.Error.Api.status= 200; code= "no_route"; message}) ->
     check (String.is_prefix message ~prefix:"No route") "success:false with HTTP 200 is an error"
   | Ok _ | Error _ -> check false "success:false with HTTP 200 is an error");
  (match Rest.decode_response ~status:401 ~body:"Unauthorized" with
   | Error `Unauthorized -> check true "401 plain text is Unauthorized"
   | Ok _ | Error _ -> check false "401 plain text is Unauthorized");
  (match
     Rest.decode_response
       ~status:401
       ~body:{|{"success": false, "code": "INVALID_API_KEY", "message": "bad key"}|}
   with
   | Error `Unauthorized -> check true "401 INVALID_API_KEY is Unauthorized"
   | Ok _ | Error _ -> check false "401 INVALID_API_KEY is Unauthorized");
  (match
     Rest.decode_response
       ~status:429
       ~body:{|{"success": false, "code": "RATE_LIMITED", "error": "RATE_LIMITED", "message": "slow down"}|}
   with
   | Error (`Api api) ->
     check (Rest.Error.Api.is_rate_limited api) "429 RATE_LIMITED is rate limited";
     check
       (match Adapter.Normalize.error (`Api api) with
        | Fluxum.Types.Error.Rate_limited -> true
        | _ -> false)
       "rate limit normalizes to Types.Error.Rate_limited"
   | Ok _ | Error _ -> check false "429 RATE_LIMITED is rate limited");
  (match
     Rest.decode_response
       ~status:422
       ~body:
         {|{"success": false, "code": "insufficient_liquidity", "message": "too thin",
            "bestImpactPct": 12.5, "maxAmountIn": "1000", "comfortableAmountIn": null}|}
   with
   | Error (`Api api) -> check (Rest.Error.Api.is_no_liquidity api) "422 insufficient_liquidity"
   | Ok _ | Error _ -> check false "422 insufficient_liquidity");
  (match Rest.decode_response ~status:410 ~body:{|{"success": false, "error": "QUOTE_EXPIRED"}|} with
   | Error (`Api api) ->
     check
       (Rest.Error.Api.is_quote_expired api && String.equal api.code "QUOTE_EXPIRED")
       "legacy [error] field fills in the code"
   | Ok _ | Error _ -> check false "legacy [error] field fills in the code");
  (match Rest.decode_response ~status:502 ~body:"<html>Bad Gateway</html>" with
   | Error (`Http (502, _)) -> check true "non-JSON 502 is Http"
   | Ok _ | Error _ -> check false "non-JSON 502 is Http");
  match Rest.decode_response ~status:200 ~body:"not json" with
  | Error (`Json_parse _) -> check true "non-JSON 200 is Json_parse"
  | Ok _ | Error _ -> check false "non-JSON 200 is Json_parse"

(* ============================================================ *)
(* Quote parsing *)
(* ============================================================ *)

let test_quote_parse () =
  printf "\n[Quote] full documented shape\n";
  let q = parse_quote_exn quote_body in
    check (String.equal q.quoteId "q_1_2_1785331092") "quoteId";
    check (q.chainId = 1) "chainId";
    check (q.blockNumber = 21876543) "blockNumber pins the chain state";
    check (q.expiresAt - q.createdAt = 120) "quote valid for 120 seconds";
    check (String.equal q.output.minimumAmount "3404760650") "on-chain minimum output";
    check (Option.equal Int.equal q.input.decimals (Some 18)) "input decimals";
    check (List.length q.routes = 2) "two route legs";
    check (List.equal String.equal q.venues ["uniswap-v3"; "uniswap-v2"]) "venues";
    check
      (Option.equal String.equal q.spender (Some "0x1111111111111111111111111111111111111111"))
      "spender";
    check
      (match q.fee with
       | Some f -> f.bps = 0 && String.equal f.amount "0"
       | None -> false)
      "fee with no integrator";
    (match q.priceImpactPct with
     | Some p -> check_float 0.185 p "priceImpactPct"
     | None -> check false "priceImpactPct present");
    let hop = List.hd_exn (List.hd_exn q.routes).hops in
      check (String.equal hop.dex "uniswap-v3") "hop dex";
      check (Option.equal String.equal hop.tokenInSymbol (Some "WETH")) "hop symbols";
      check (Rest.Types.seconds_left q ~now:1785331200 = 12) "seconds_left"

let test_quote_split_and_price () =
  printf "\n[Quote] pool split and price\n";
  let q = parse_quote_exn quote_body in
    (match ok_or_fail ~msg:"route_split" (Rest.Types.route_split q) with
     | Some [(_, a); (_, b)] ->
       check_float 0.6 a "first leg carries 60%";
       check_float 0.4 b "second leg carries 40%";
       check_float 1.0 (a +. b) "split sums to 100%"
     | Some _ | None -> check false "two legs in split");
    match ok_or_fail ~msg:"price" (Rest.Types.price q) with
    | Some p -> check_float ~tolerance:1e-6 3421.87 p "1 WETH = 3421.87 USDC"
    | None -> ()

let test_quote_nulls_and_minimal () =
  printf "\n[Quote] nulls and an older, minimal response\n";
  let r = parse_bare_quote_exn reverse_quote_json in
    check (Option.is_none r.priceImpactPct) "null priceImpactPct is None";
    check (Option.is_none r.gasEstimateWei) "null gasEstimateWei is None";
    check (Option.is_none r.spender) "null spender is None";
    check r.stale "stale flag";
    let m = parse_bare_quote_exn minimal_quote_json in
      check (Option.is_none m.fee && List.is_empty m.routes) "missing fee and routes default";
      check (m.slippageBps = 50) "missing slippageBps defaults to 50";
      check (Result.is_error (Rest.Types.price m)) "unknown decimals: price refuses";
      check
        (Result.is_error (Adapter.Normalize.ticker m))
        "unknown decimals: ticker refuses rather than guessing";
      match Rest.parse_quote_response (Yojson.Safe.from_string {|{"quote": {"chainId": 1}}|}) with
      | Error (`Json_parse _) -> check true "missing required fields is Json_parse"
      | Ok _ | Error _ -> check false "missing required fields is Json_parse"

(* ============================================================ *)
(* Swap (calldata as data) *)
(* ============================================================ *)

let test_swap_parse () =
  printf "\n[Swap] quote plus unsigned calldata\n";
  match Rest.decode_response ~status:200 ~body:swap_body with
  | Error e -> check false (rest_error_to_string e)
  | Ok data ->
    (match Rest.parse_swap data with
     | Error e -> check false (rest_error_to_string e)
     | Ok s ->
       check
         (String.equal s.transaction.to_ "0x1111111111111111111111111111111111111111")
         "transaction.to";
       check (String.equal s.transaction.data "0xdeadbeef") "transaction.data";
       check (String.equal s.transaction.value "0") "transaction.value";
       check
         (Option.equal String.equal s.transaction.minAmountOut (Some s.quote.output.minimumAmount))
         "calldata floor matches quote minimum";
       check (Option.equal Bool.equal s.transaction.routerDeployed (Some true)) "routerDeployed";
       check (s.quote.blockNumber = 21876543) "embedded quote parsed")

(* ============================================================ *)
(* Request bodies *)
(* ============================================================ *)

let field json key = Yojson.Safe.Util.member key json

let test_request_bodies () =
  printf "\n[Request] quote and swap bodies\n";
  let b =
    Rest.quote_body
      ~chain_id:1
      ~token_in:weth
      ~token_out:usdc
      ~sell:(Rest.Sell.Base_units "1000000000000000000")
      ~slippage_bps:50
      ()
  in
    check
      (Yojson.Safe.equal
         b
         (`Assoc
           [ ("chainId", `Int 1)
           ; ("tokenIn", `String weth)
           ; ("tokenOut", `String usdc)
           ; ("amountIn", `String "1000000000000000000")
           ; ("slippageBps", `Int 50) ]))
      "quote body matches the documented example";
    let h = Rest.quote_body ~chain_id:1 ~token_in:weth ~token_out:usdc ~sell:(Rest.Sell.Human "1.5") () in
      check
        (Yojson.Safe.equal (field h "amount") (`String "1.5")
         && Yojson.Safe.equal (field h "amountIn") `Null)
        "human amount sends [amount], never both";
      check (Yojson.Safe.equal (field h "slippageBps") `Null) "unset options are omitted";
      let s =
        Rest.swap_body
          ~chain_id:1
          ~token_in:weth
          ~token_out:usdc
          ~sell:(Rest.Sell.Base_units "1")
          ~taker:"0xabc"
          ~deadline_secs:300
          ()
      in
        check (Yojson.Safe.equal (field s "taker") (`String "0xabc")) "swap body has taker";
        check (Yojson.Safe.equal (field s "deadlineSecs") (`Int 300)) "swap body deadline";
        check (Yojson.Safe.equal (field s "toChainId") `Null) "no cross-chain field"

(* ============================================================ *)
(* Tokens and chains *)
(* ============================================================ *)

let test_tokens_and_chains () =
  printf "\n[Tokens/Chains] listing endpoints\n";
  (match Result.bind (Rest.decode_response ~status:200 ~body:tokens_body) ~f:Rest.parse_tokens_page with
   | Error e -> check false (rest_error_to_string e)
   | Ok page ->
     check (List.length page.tokens = 2) "two tokens";
     check (page.hasMore && Option.equal Int.equal page.nextOffset (Some 60)) "paging fields";
     let real, fake =
       match page.tokens with
       | [a; b] -> (a, b)
       | _ -> failwith "expected two tokens"
     in
     let real_info = Adapter.Normalize.symbol_info real in
     let fake_info = Adapter.Normalize.symbol_info fake in
       check
         (String.equal real_info.symbol real.address && String.equal real_info.status "listed")
         "symbol_info keys by address, marks listed";
       check (String.equal fake_info.status "indexed") "same ticker, unlisted contract");
  match Result.bind (Rest.decode_response ~status:200 ~body:chains_body) ~f:Rest.parse_chains with
  | Error e -> check false (rest_error_to_string e)
  | Ok r ->
    check (List.length r.chains = 2) "two chains";
    check
      (List.exists r.chains ~f:(fun (c : Rest.Types.chain) -> c.chainId = 8453 && not c.available))
      "unavailable chain flagged";
    check
      (Option.equal Int.equal (Rest.Chains.of_key "Base") (Some 8453))
      "chain key lookup"

(* ============================================================ *)
(* Adapter normalization *)
(* ============================================================ *)

let test_normalize () =
  printf "\n[Normalize] ticker, book, symbols\n";
  let q = parse_quote_exn quote_body in
    (match ok_or_fail ~msg:"ticker" (Adapter.Normalize.ticker q) with
     | Some t ->
       check_float 3421.87 t.last_price "ticker price";
       check (String.equal t.symbol "WETH-USDC") "ticker symbol from hop symbols"
     | None -> ());
    let r = parse_bare_quote_exn reverse_quote_json in
      (match ok_or_fail ~msg:"order_book" (Adapter.Normalize.order_book (q, r)) with
       | Some b ->
         let bid = List.hd_exn b.bids in
         let ask = List.hd_exn b.asks in
           check_float 3421.87 bid.price "bid: selling 1 WETH";
           check_float ~tolerance:1e-4 (3421.87 /. 0.99) ask.price "ask: buying back 0.99 WETH";
           check Float.(ask.price > bid.price) "ask above bid";
           check_float 0.99 ask.volume "ask volume in base units";
           check (b.epoch = 21876543) "book epoch is the block number"
       | None -> ());
      (match Adapter.pair_of_symbol ~chain_id:1 "ETH-USDC" with
       | Ok (b, qt) ->
         check
           (String.equal b Rest.Tokens.native && String.equal qt Rest.Tokens.usdc)
           "ETH shortcut is the native zero address"
       | Error e -> check false e);
      check
        (Result.is_error (Adapter.pair_of_symbol ~chain_id:8453 "ETH-USDC"))
        "shortcuts are Ethereum-only";
      check (Result.is_ok (Adapter.pair_of_symbol ~chain_id:8453 "0xa-0xb")) "addresses anywhere";
      check (Result.is_error (Adapter.pair_of_symbol ~chain_id:1 "ETHUSDC")) "needs a dash";
      check
        (match Adapter.Normalize.error `Unauthorized with
         | Fluxum.Types.Error.Auth_failed -> true
         | _ -> false)
        "missing key normalizes to Auth_failed";
      let summary = Lcx_liberty.describe_quote q in
        check
          (String.is_substring summary ~substring:"block 21876543"
           && String.is_substring summary ~substring:"60.0%")
          "describe_quote shows block and split"

let test_config () =
  printf "\n[Config] key comes from the caller or LCX_API_KEY\n";
  let (module C) = Lcx_liberty.Cfg.of_chain_id ~api_key:"test-key" 8453 in
    check (C.chain_id = 8453) "of_chain_id sets chain";
    check (Option.equal String.equal C.api_key (Some "test-key")) "explicit key wins";
    check (String.equal C.api_url "https://swap-api.lcx.com") "default base URL";
    check (String.equal Lcx_liberty.Cfg.api_key_env_var "LCX_API_KEY") "env var name"

let () =
  printf "\n===========================================\n";
  printf "LCX Liberty DEX Unit Tests\n";
  printf "===========================================\n";
  test_envelope ();
  test_quote_parse ();
  test_quote_split_and_price ();
  test_quote_nulls_and_minimal ();
  test_swap_parse ();
  test_request_bodies ();
  test_tokens_and_chains ();
  test_normalize ();
  test_config ();
  printf "\n===========================================\n";
  printf "Total: %d  Passed: %d  Failed: %d\n" !tests_run !tests_passed !tests_failed;
  printf "===========================================\n";
  match !tests_failed with
  | 0 -> exit 0
  | _ -> exit 1
