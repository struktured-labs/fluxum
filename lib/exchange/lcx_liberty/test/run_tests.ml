(* LCX Liberty DEX adapter unit tests.

   No network, no API key. Responses are either samples built by hand from the
   fields LCX documents (dex.lcx.com/docs, lcx-liberty-sdk 1.10.1 types) or
   captured fixtures, see Support. *)

open Core
module Rest = Lcx_liberty.Rest
module Adapter = Lcx_liberty.Fluxum_adapter.Adapter

open Support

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
  match Rest.decode_response ~status:200 ~body () with
  | Error e -> failwithf "decode failed: %s" (rest_error_to_string e) ()
  | Ok data ->
    (match (Rest.parse Rest.Types.quote_response_of_yojson) data with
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
  (match Rest.decode_response ~status:200 ~body:(envelope {|{"x": 1}|}) () with
   | Ok (`Assoc [("x", `Int 1)]) -> check true "success:true returns data"
   | Ok _ | Error _ -> check false "success:true returns data");
  (match
     Rest.decode_response
       ~status:200
       ~body:{|{"success": false, "code": "no_route", "message": "No route found for this pair at this size."}|}
       ()
   with
   | Error (`Api {Rest.Error.Api.status= 200; code= "no_route"; message; _}) ->
     check (String.is_prefix message ~prefix:"No route") "success:false with HTTP 200 is an error"
   | Ok _ | Error _ -> check false "success:false with HTTP 200 is an error");
  (match Rest.decode_response ~status:401 ~body:"Unauthorized" () with
   | Error (`Unauthorized {message= "Unauthorized"; _}) ->
     check true "401 plain text is Unauthorized"
   | Ok _ | Error _ -> check false "401 plain text is Unauthorized");
  (match
     Rest.decode_response
       ~status:401
       ~body:{|{"success": false, "code": "INVALID_API_KEY", "message": "bad key"}|}
       ()
   with
   | Error (`Unauthorized {code= "INVALID_API_KEY"; message= "bad key"; _}) ->
     check true "401 INVALID_API_KEY is Unauthorized"
   | Ok _ | Error _ -> check false "401 INVALID_API_KEY is Unauthorized");
  (match
     Rest.decode_response
       ~status:429
       ~body:{|{"success": false, "code": "RATE_LIMITED", "error": "RATE_LIMITED", "message": "slow down"}|}
       ()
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
       ()
   with
   | Error (`Api api) -> check (Rest.Error.Api.is_no_liquidity api) "422 insufficient_liquidity"
   | Ok _ | Error _ -> check false "422 insufficient_liquidity");
  (match Rest.decode_response ~status:410 ~body:{|{"success": false, "error": "QUOTE_EXPIRED"}|} () with
   | Error (`Api api) ->
     check
       (Rest.Error.Api.is_quote_expired api && String.equal api.code "QUOTE_EXPIRED")
       "legacy [error] field fills in the code"
   | Ok _ | Error _ -> check false "legacy [error] field fills in the code");
  (match Rest.decode_response ~status:502 ~body:"<html>Bad Gateway</html>" () with
   | Error (`Http (502, _)) -> check true "non-JSON 502 is Http"
   | Ok _ | Error _ -> check false "non-JSON 502 is Http");
  match Rest.decode_response ~status:200 ~body:"not json" () with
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
      match (Rest.parse Rest.Types.quote_response_of_yojson) (Yojson.Safe.from_string {|{"quote": {"chainId": 1}}|}) with
      | Error (`Json_parse _) -> check true "missing required fields is Json_parse"
      | Ok _ | Error _ -> check false "missing required fields is Json_parse"

(* ============================================================ *)
(* Swap (calldata as data) *)
(* ============================================================ *)

let test_swap_parse () =
  printf "\n[Swap] quote plus unsigned calldata\n";
  match Rest.decode_response ~status:200 ~body:swap_body () with
  | Error e -> check false (rest_error_to_string e)
  | Ok data ->
    (match Rest.parse Rest.Types.swap_of_yojson data with
     | Error e -> check false (rest_error_to_string e)
     | Ok s ->
       (match s.transaction.call with
        | None -> check false "transaction has a call"
        | Some call ->
          check_string
            ~expected:"0x1111111111111111111111111111111111111111"
            call.to_
            "transaction.to";
          check_string ~expected:"0xdeadbeef" call.data "transaction.data";
          check_string ~expected:"0" call.value "transaction.value");
       check
         (Option.equal String.equal s.transaction.minAmountOut (Some s.quote.output.minimumAmount))
         "calldata floor matches quote minimum";
       check s.transaction.routerDeployed "routerDeployed";
       check (s.quote.blockNumber = 21876543) "embedded quote parsed")

(* ============================================================ *)
(* Request bodies *)
(* ============================================================ *)

let field json key = Yojson.Safe.Util.member key json

let test_request_bodies () =
  printf "\n[Request] quote and swap bodies\n";
  let b =
    Rest.Body.quote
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
    let h = Rest.Body.quote ~chain_id:1 ~token_in:weth ~token_out:usdc ~sell:(Rest.Sell.Human "1.5") () in
      check
        (Yojson.Safe.equal (field h "amount") (`String "1.5")
         && Yojson.Safe.equal (field h "amountIn") `Null)
        "human amount sends [amount], never both";
      check (Yojson.Safe.equal (field h "slippageBps") `Null) "unset options are omitted";
      let s =
        Rest.Body.swap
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
  (match Result.bind (Rest.decode_response ~status:200 ~body:tokens_body ()) ~f:(Rest.parse Rest.Types.tokens_page_of_yojson) with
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
  match Result.bind (Rest.decode_response ~status:200 ~body:chains_body ()) ~f:(Rest.parse Rest.Types.chains_response_of_yojson) with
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
        (match Adapter.Normalize.error `Missing_api_key with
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

(* ============================================================ *)
(* Captured responses *)
(* ============================================================ *)

let decode_fixture ?(status = 200) name of_yojson =
  Rest.decode_response ~status ~body:(fixture name) ()
  |> Result.bind ~f:(Rest.parse of_yojson)

let with_fixture name of_yojson ~f =
  with_ok ~msg:name ~to_string:rest_error_to_string (decode_fixture name of_yojson) ~f

let error_of_fixture ~status name : Rest.Error.t option =
  match Rest.decode_response ~status ~body:(fixture name) () with
  | Error e -> Some e
  | Ok _ -> None

let api_error_of_fixture ~status name =
  match error_of_fixture ~status name with
  | Some (`Api api) -> api
  | Some _ | None -> failwithf "%s is not an API error" name ()

let with_quote name ~f =
  with_fixture name Rest.Types.quote_response_of_yojson ~f:(fun r -> f r.quote)

let hops (q : Rest.Types.quote) =
  List.concat_map q.routes ~f:(fun (r : Rest.Types.route) -> r.hops)

let test_uniswap_v4 () =
  printf "\n[Uniswap v4] pools with an ID and no address\n";
  with_quote "quote_v4_split" ~f:(fun q ->
    let v4, addressed =
      List.partition_tf (hops q) ~f:(fun hop -> String.equal hop.dex "uniswap-v4")
    in
      check (not (List.is_empty v4)) "a split route with a v4 leg decodes";
      check
        (List.for_all v4 ~f:(fun hop ->
           Option.is_none hop.pool
           && Option.exists hop.poolId ~f:(fun id -> String.length id = 66)))
        "v4 hop: pool is None, poolId is the 32-byte ID";
      check
        (List.for_all addressed ~f:(fun hop ->
           Option.is_some hop.pool
           && Option.equal String.equal (Rest.Types.hop_pool hop) hop.pool))
        "other hops keep their pool address";
      let summary = Lcx_liberty.describe_quote q in
        check
          (List.for_all v4 ~f:(fun hop ->
             String.is_substring
               summary
               ~substring:("uniswap-v4:" ^ Option.value_exn hop.poolId)))
          "describe_quote identifies a v4 pool by its ID");
  with_quote "quote_v4_only" ~f:(fun q ->
    check
      (List.for_all (hops q) ~f:(fun hop -> Option.is_none hop.pool))
      "a route with only v4 pools decodes";
    check (Result.is_ok (Adapter.Normalize.ticker q)) "and normalizes to a ticker");
  match
    Rest.Types.hop_of_yojson (`Assoc [("dex", `String "x"); ("tokenIn", `String "0xa")])
  with
  | Ok hop -> check (Option.is_none (Rest.Types.hop_pool hop)) "a hop with neither decodes"
  | Error e -> check false e

let test_native_labels () =
  printf "\n[Ticker] a native coin goes by its own symbol\n";
  let symbol name ~f =
    with_quote name ~f:(fun q ->
      with_ok ~msg:name ~to_string:Fn.id (Adapter.Normalize.ticker q) ~f:(fun t ->
        f t.symbol))
  in
    symbol "quote_native_in" ~f:(fun s ->
      check_string ~expected:"ETH-USDC" s "selling ETH is ETH-USDC, not WETH-USDC");
    symbol "quote_native_out" ~f:(fun s ->
      check_string ~expected:"USDC-ETH" s "buying ETH is USDC-ETH");
    check_string
      ~expected:"BNB-0xdead"
      (Adapter.Normalize.pair_symbol
         {(parse_bare_quote_exn minimal_quote_json) with chainId= 56})
      "the symbol follows the chain; an unknown token keeps its address";
    check
      (Option.is_none (Rest.Chains.native_symbol 424242))
      "an unknown chain has no native symbol"

let test_errors () =
  printf "\n[Errors] LCX's own code and message survive\n";
  (match error_of_fixture ~status:401 "error_invalid_api_key" with
   | Some (`Unauthorized api as e) ->
     check_string ~expected:"INVALID_API_KEY" api.code "401 keeps the code";
     check
       (String.is_substring (Rest.Error.to_string e) ~substring:api.message
        && not (String.is_substring (Rest.Error.to_string e) ~substring:"required"))
       "401 prints LCX's message, not \"API key required\""
   | Some _ | None -> check false "401 INVALID_API_KEY is Unauthorized");
  List.iter ["IP_NOT_ALLOWED"; "ORIGIN_NOT_ALLOWED"] ~f:(fun code ->
    let body = sprintf {|{"success": false, "code": %S, "message": "blocked"}|} code in
      match Rest.decode_response ~status:403 ~body () with
      | Error (`Unauthorized _ as e) ->
        check
          (match Adapter.Normalize.error e with
           | Fluxum.Types.Error.Auth_failed -> true
           | _ -> false)
          (sprintf "403 %s normalizes to Auth_failed" code)
      | Ok _ | Error _ -> check false (sprintf "403 %s is Unauthorized" code));
  (match
     Rest.decode_response
       ~status:403
       ~body:{|{"success": false, "code": "SOMETHING_ELSE", "message": "no"}|}
       ()
   with
   | Error (`Api _) -> check true "another 403 is not an auth failure"
   | Ok _ | Error _ -> check false "another 403 is not an auth failure");
  let quota =
    Rest.Error.Api.of_json
      ~status:429
      (`Assoc [("code", `String "QUOTA_EXCEEDED"); ("message", `String "month spent")])
  in
    check
      (Rest.Error.Api.is_quota_exceeded quota && not (Rest.Error.Api.is_rate_limited quota))
      "a spent quota is not a rate limit";
    check
      (match Adapter.Normalize.error (`Api quota) with
       | Fluxum.Types.Error.Exchange_specific {code= "QUOTA_EXCEEDED"; _} -> true
       | _ -> false)
      "so callers are not told to retry";
    check
      (match Adapter.Normalize.error (`Timeout (Time_ns.Span.of_int_sec 1)) with
       | Fluxum.Types.Error.Exchange_specific {code= "timeout"; _} -> true
       | _ -> false)
      "a timeout normalizes to its own code";
    check
      (match Adapter.Normalize.error (`Network (Failure "refused")) with
       | Fluxum.Types.Error.Transport (Failure msg) -> String.equal msg "refused"
       | _ -> false)
      "a network failure keeps its exception"

let test_error_details () =
  printf "\n[Errors] typed details\n";
  let thin = api_error_of_fixture ~status:422 "error_insufficient_liquidity" in
    check
      (Rest.Error.Api.is_no_liquidity thin && Option.is_some thin.details.maxAmountIn)
      "insufficient_liquidity carries maxAmountIn";
    let venue = api_error_of_fixture ~status:400 "error_unknown_venue" in
      check
        (not (List.is_empty venue.details.unknownVenues)
         && not (List.is_empty venue.details.validVenues))
        "UNKNOWN_VENUE lists the bad and the valid keys";
      let permit = api_error_of_fixture ~status:400 "error_permit_unsupported" in
        check
          (Option.is_some permit.details.permit2 && Option.is_some permit.details.spender)
          "PERMIT_UNSUPPORTED says what to approve instead";
        check
          (Rest.Error.Api.is_quote_expired
             (api_error_of_fixture ~status:410 "error_quote_expired"))
          "an expired quote";
        check
          (Option.is_some
             (api_error_of_fixture ~status:422 "error_stablecoin_below_floor").details
               .refusalReason)
          "a stablecoin refusal carries its reason";
        let odd =
          (Rest.Error.Api.of_json
             ~status:422
             (Yojson.Safe.from_string
                {|{"maxAmountIn": 5, "venues": "x", "bestImpactPct": 12}|}))
            .details
        in
          check
            (Option.is_none odd.maxAmountIn
             && List.is_empty odd.venues
             && Option.equal Float.equal odd.bestImpactPct (Some 12.))
            "an oddly typed detail is dropped, the rest is kept"

let test_error_size () =
  printf "\n[Errors] messages stay short\n";
  let big = String.make 100_000 'a' in
  let short result =
    match result with
    | Error e -> String.length (rest_error_to_string e) < 500
    | Ok _ -> false
  in
    check
      (short (Rest.parse Rest.Types.quote_response_of_yojson (`Assoc [("x", `String big)])))
      "a decode failure does not print the whole body";
    check (short (Rest.decode_response ~status:502 ~body:big ())) "nor does an HTTP failure";
    check (short (Rest.decode_response ~status:200 ~body:big ())) "nor does non-JSON";
    match
      decode_fixture "quote_v4_only" Rest.Types.swap_of_yojson |> Result.map ~f:ignore
    with
    | Error (`Json_parse msg) ->
      check (String.is_substring msg ~substring:"swap") "it names the field that failed"
    | Ok () | Error _ -> check false "it names the field that failed"

let test_nullable_tokens () =
  printf "\n[Tokens] nulls, paging\n";
  let page json =
    Rest.parse Rest.Types.tokens_page_of_yojson (Yojson.Safe.from_string json)
  in
    with_ok
      ~msg:"null decimals"
      ~to_string:rest_error_to_string
      (page
         {|{"tokens": [{"address": "0xa", "symbol": null, "name": null, "decimals": null},
                       {"address": "0xb", "symbol": "B", "decimals": 6}]}|})
      ~f:(fun page ->
        check (List.length page.tokens = 2) "one token without decimals keeps the page";
        let info = Adapter.Normalize.symbol_info (List.hd_exn page.tokens) in
          check_string ~expected:"0xa" info.base_currency "no symbol falls back to the address");
    let next json = Result.bind (page json) ~f:(fun p ->
      Rest.Types.next_offset p |> Result.map_error ~f:(fun e -> `Json_parse e)) in
    let is_next expected = function
      | Ok actual -> Option.equal Int.equal expected actual
      | Error _ -> false
    in
      check
        (is_next (Some 200) (next {|{"tokens": [{"address": "0xa"}], "hasMore": true, "nextOffset": 200}|}))
        "a short page can still have more";
      check
        (is_next None (next {|{"tokens": [{"address": "0xa"}], "hasMore": false, "nextOffset": null}|}))
        "hasMore false is the end";
      check
        (is_next (Some 2002) (next {|{"tokens": [], "offset": 2001, "hasMore": true, "nextOffset": 2002}|}))
        "an empty page can still have more, as seen live";
      check
        (Result.is_error (next {|{"tokens": [{"address": "0xa"}], "offset": 200, "hasMore": true, "nextOffset": 200}|}))
        "an offset that does not advance is an error, not a loop";
      with_fixture "tokens" Rest.Types.tokens_page_of_yojson ~f:(fun page ->
        check (page.hasMore && Option.is_some page.nextOffset) "captured page has more");
      with_fixture "tokens_end" Rest.Types.tokens_page_of_yojson ~f:(fun page ->
        check (not page.hasMore) "captured last page")

let test_chain_fields () =
  printf "\n[Chains] fields a caller needs before swapping\n";
  with_fixture "chains" Rest.Types.chains_response_of_yojson ~f:(fun {chains} ->
    let find id = List.find_exn chains ~f:(fun (c : Rest.Types.chain) -> c.chainId = id) in
      check
        (Option.equal Bool.equal (find 1).routerDeployed (Some true)
         && Option.is_some (find 1).router
         && Option.is_some (find 1).ready)
        "router, routerDeployed and ready";
      check (find 5042).nativeIsToken "Arc's gas coin is itself a token";
      check
        (List.for_all chains ~f:(fun c ->
           Option.equal
             String.equal
             (Rest.Chains.native_symbol c.chainId)
             (Some c.nativeSymbol)))
        "Rest.Chains agrees on native symbols")

let test_unsigned_transactions () =
  printf "\n[Transactions] unsigned calldata\n";
  let calls_router (t : Rest.Types.transaction) =
    match t.call with
    | Some call ->
      String.is_prefix call.to_ ~prefix:"0x" && String.is_prefix call.data ~prefix:"0x"
    | None -> false
  in
    with_fixture "swap" Rest.Types.swap_of_yojson ~f:(fun s ->
      check (calls_router s.transaction) "swap has to and data";
      check
        (Option.equal
           String.equal
           (Option.map s.transaction.call ~f:(fun call -> call.value))
           (Some "0"))
        "an ERC-20 sale sends no value";
      check (Option.is_some s.transaction.simulation) "simulation result");
    with_fixture "swap_native" Rest.Types.swap_of_yojson ~f:(fun s ->
      check
        (Option.equal
           String.equal
           (Option.map s.transaction.call ~f:(fun call -> call.value))
           (Some s.quote.input.amount))
        "a native sale sends the input as value");
    with_fixture "build" Rest.Types.transaction_of_yojson ~f:(fun t ->
      check (calls_router t) "build has to and data");
    let transaction json = Rest.Types.transaction_of_yojson (Yojson.Safe.from_string json) in
    let has_no_call = function
      | Ok ({call= None; _} : Rest.Types.transaction) -> true
      | Ok {call= Some _; _} | Error _ -> false
    in
      check
        (has_no_call (transaction {|{"swap": null, "routerDeployed": false}|}))
        "no router: no call";
      check
        (has_no_call
           (transaction {|{"to": "0x0", "data": "0x", "value": "0", "routerDeployed": false}|}))
        "no router: a placeholder call is not handed out";
      check
        (Result.is_error (transaction {|{"swap": {"to": "0x1"}}|}))
        "a call without data is an error"

(* Every captured response decodes, and the parts callers act on are there. *)
let test_captured_endpoints () =
  printf "\n[Endpoints] captured responses decode\n";
  let open Rest.Types in
  let holds name of_yojson msg ~f =
    with_fixture name of_yojson ~f:(fun v -> check (f v) (sprintf "%s: %s" name msg))
  in
  let bare name of_yojson msg ~f =
    with_ok
      ~msg:name
      ~to_string:rest_error_to_string
      (Rest.parse of_yojson (Yojson.Safe.from_string (fixture name)))
      ~f:(fun v -> check (f v) (sprintf "%s: %s" name msg))
  in
  let some = Option.is_some in
  let any list = not (List.is_empty list) in
    bare "health" health_of_yojson "status" ~f:(fun h -> not (String.is_empty h.status));
    bare "ready" readiness_of_yojson "chains by ID" ~f:(fun r -> some (Keyed.find r.chains "1"));
    holds "venues" venues_response_of_yojson "keys" ~f:(fun r -> any r.venues);
    holds "usage" usage_of_yojson "limits" ~f:(fun u -> u.rateLimit.perSecond = 5);
    holds "plans" plans_response_of_yojson "a plan without a cap" ~f:(fun r ->
      List.exists r.plans ~f:(fun p -> Option.is_none p.monthlyCalls));
    holds "stats" stats_of_yojson "pools" ~f:(fun s -> s.pools > 0);
    holds "price" price_of_yojson "usd" ~f:(fun p -> some p.usd);
    holds "price_unpriced" price_of_yojson "no price, with a reason" ~f:(fun p ->
      Option.is_none p.usd && some p.reason);
    holds "prices" price_batch_of_yojson "keyed by address" ~f:(fun b ->
      List.for_all (Keyed.to_alist b.prices) ~f:(fun (token, usd) ->
        String.is_prefix token ~prefix:"0x" && Float.(usd > 0.)));
    holds "price_history" historic_price_of_yojson "day" ~f:(fun p ->
      String.length p.day = 10);
    holds "allowance" allowance_of_yojson "spender" ~f:(fun a -> some a.spender);
    holds "allowance_native" allowance_of_yojson "a native coin needs none" ~f:(fun a ->
      (not a.required) && Option.is_none a.allowance);
    holds "permit" typed_data_of_yojson "typed data" ~f:(fun p ->
      String.equal p.primaryType "Permit");
    holds "quote_venue_filter" quote_response_of_yojson "filter echoed" ~f:(fun r ->
      some r.quote.venueFilter);
    holds
      "cross_quote"
      Cross_chain.quote_response_of_yojson
      "bridge leg and known shape"
      ~f:(fun r ->
        List.exists r.quote.legs ~f:(function
          | Bridge _ -> true
          | Swap _ -> false)
        && (match r.quote.shape with
            | Other _ -> false
            | Direct | Swap_bridge | Bridge_swap | Swap_bridge_swap -> true));
    holds "cross_build" Cross_chain.build_of_yojson "call and transfer ID" ~f:(fun b ->
      String.is_prefix b.transactionRequest.data ~prefix:"0x"
      && not (String.is_empty b.transferId));
    holds "multi_quote" Multi.quote_of_yojson "legs" ~f:(fun q -> any q.sells && any q.buys);
    holds "multi_build_permit2" Multi.build_of_yojson "typed data to sign" ~f:(fun b ->
      some b.permit2);
    holds "multi_build_allowance" Multi.build_of_yojson "nothing to sign" ~f:(fun b ->
      Option.is_none b.permit2);
    holds "multi_corridors" Multi.corridors_of_yojson "corridors" ~f:(fun c ->
      any c.corridors);
    holds "multi_xquote" Multi.cross_quote_of_yojson "outputs" ~f:(fun q -> any q.outputs);
    holds "multi_xbuild" Multi.cross_build_of_yojson "call" ~f:(fun b ->
      String.is_prefix b.transactionRequest.data ~prefix:"0x");
    holds "stablecoin_coins" Stablecoin.coins_of_yojson "EUR reference" ~f:(fun c ->
      any c.chains && some (Keyed.find c.references "EUR"));
    holds "stablecoin_quote" Stablecoin.quote_response_of_yojson "par verdict" ~f:(fun r ->
      Float.(r.stablecoin.maxParDeviationBps > 0.));
    holds "stablecoin_swap" Stablecoin.swap_response_of_yojson "call" ~f:(fun r ->
      some r.transaction.call);
    holds "rwa_assets" Rwa.assets_of_yojson "assets" ~f:(fun r -> any r.chains);
    holds "rwa_quote" Rwa.quote_response_of_yojson "reference verdict" ~f:(fun r ->
      not (String.is_empty r.rwa.asset.symbol));
    holds "rwa_swap" Rwa.swap_response_of_yojson "call" ~f:(fun r ->
      some r.transaction.call);
    holds "bridge_transfers" Bridge.transfers_page_of_yojson "transfers" ~f:(fun p ->
      any p.transfers);
    holds
      "bridge_transfers_intents"
      Bridge.transfers_page_of_yojson
      "a transfer not on chain yet has only an intent ID"
      ~f:(fun p ->
        List.length p.transfers = 5
        && List.for_all p.transfers ~f:(fun t -> some t.transferId || some t.intentId)
        && List.exists p.transfers ~f:(fun t -> Option.is_none t.transferId));
    holds "bridge_transfer" Bridge.transfer_of_yojson "known state" ~f:(fun t ->
      match t.state with
      | Other _ -> false
      | _ -> true);
    holds "bridge_health" Bridge.health_of_yojson "chains" ~f:(fun h ->
      any (Keyed.to_alist h.chains));
    holds "swaps_empty" Swap_history.page_of_yojson "coverage" ~f:(fun p ->
      List.is_empty p.swaps && any p.coverage);
    holds "swaps_health" Swap_history.health_of_yojson "chains" ~f:(fun h -> any h.chains)

(* What --json prints. Encoders are generated, but not safe by construction: a
   default is compared with polymorphic equality. *)
let test_round_trips () =
  printf "\n[Encoding] every response encodes, and decodes to the same again\n";
  let open Rest.Types in
  let round_trips ?(enveloped = true) name of_yojson to_yojson =
    let decoded =
      match enveloped with
      | true -> decode_fixture name of_yojson
      | false -> Rest.parse of_yojson (Yojson.Safe.from_string (fixture name))
    in
      with_ok ~msg:name ~to_string:rest_error_to_string decoded ~f:(fun value ->
        check
          (match to_yojson value with
           | exception Invalid_argument _ -> false
           | json ->
             (match of_yojson json with
              | Ok again -> Yojson.Safe.equal json (to_yojson again)
              | Error _ -> false))
          name)
  in
    round_trips ~enveloped:false "health" health_of_yojson health_to_yojson;
    round_trips ~enveloped:false "ready" readiness_of_yojson readiness_to_yojson;
    round_trips "chains" chains_response_of_yojson chains_response_to_yojson;
    round_trips "venues" venues_response_of_yojson venues_response_to_yojson;
    round_trips "usage" usage_of_yojson usage_to_yojson;
    round_trips "plans" plans_response_of_yojson plans_response_to_yojson;
    round_trips "stats" stats_of_yojson stats_to_yojson;
    round_trips "tokens" tokens_page_of_yojson tokens_page_to_yojson;
    round_trips "price" price_of_yojson price_to_yojson;
    round_trips "prices" price_batch_of_yojson price_batch_to_yojson;
    round_trips "price_history" historic_price_of_yojson historic_price_to_yojson;
    round_trips "allowance" allowance_of_yojson allowance_to_yojson;
    round_trips "permit" typed_data_of_yojson typed_data_to_yojson;
    round_trips "quote_v4_split" quote_response_of_yojson quote_response_to_yojson;
    round_trips "swap" swap_of_yojson swap_to_yojson;
    round_trips "build" transaction_of_yojson transaction_to_yojson;
    Cross_chain.(
      round_trips "cross_quote" quote_response_of_yojson quote_response_to_yojson;
      round_trips "cross_build" build_of_yojson build_to_yojson);
    Multi.(
      round_trips "multi_quote" quote_of_yojson quote_to_yojson;
      round_trips "multi_build_permit2" build_of_yojson build_to_yojson;
      round_trips "multi_corridors" corridors_of_yojson corridors_to_yojson;
      round_trips "multi_xquote" cross_quote_of_yojson cross_quote_to_yojson;
      round_trips "multi_xbuild" cross_build_of_yojson cross_build_to_yojson);
    Stablecoin.(
      round_trips "stablecoin_coins" coins_of_yojson coins_to_yojson;
      round_trips "stablecoin_quote" quote_response_of_yojson quote_response_to_yojson;
      round_trips "stablecoin_swap" swap_response_of_yojson swap_response_to_yojson);
    Rwa.(
      round_trips "rwa_assets" assets_of_yojson assets_to_yojson;
      round_trips "rwa_quote" quote_response_of_yojson quote_response_to_yojson;
      round_trips "rwa_swap" swap_response_of_yojson swap_response_to_yojson);
    Bridge.(
      round_trips "bridge_transfers" transfers_page_of_yojson transfers_page_to_yojson;
      round_trips "bridge_transfer" transfer_of_yojson transfer_to_yojson;
      round_trips "bridge_health" health_of_yojson health_to_yojson);
    Swap_history.(
      round_trips "swaps_empty" page_of_yojson page_to_yojson;
      round_trips "swaps_health" health_of_yojson health_to_yojson)

(* The row LCX documents; no live wallet with history was at hand. *)
let test_swap_history_row () =
  printf "\n[History] a swap row\n";
  let row =
    {|{"chainId": 1, "txHash": "0xaa", "blockNumber": 5, "blockTime": 1785331092,
       "txIndex": 0, "logIndex": 3, "user": "0xbb", "tokenIn": "0xc", "tokenOut": "0xd",
       "amountIn": "10", "amountOut": "20", "feeAmount": "0", "integrator": null,
       "router": "0xe", "routerKind": "core", "method": "swapSplit",
       "selector": "0x12345678", "source": "receipt", "status": "success",
       "gasUsed": 210000, "toChainId": null, "bridgeTransferId": null}|}
  in
    match Rest.Types.Swap_history.row_of_yojson (Yojson.Safe.from_string row) with
    | Ok row ->
      check
        (Option.equal String.equal row.method_ (Some "swapSplit")
         && Option.is_none row.toChainId)
        "documented row decodes"
    | Error e -> check false e

let test_open_variants () =
  printf "\n[Variants] values LCX adds later\n";
  let open Rest.Types in
    check
      (match Bridge.State.of_yojson (`String "TELEPORTED") with
       | Ok (Other "TELEPORTED") -> true
       | Ok _ | Error _ -> false)
      "an unknown state is kept, not refused";
    check
      (Yojson.Safe.equal
         (Bridge.State.to_yojson Src_confirmed)
         (`String "SRC_CONFIRMED"))
      "a known state keeps its wire name";
    check
      (Result.is_error
         (Cross_chain.leg_of_yojson (`Assoc [("kind", `String "teleport")])))
      "an unknown leg kind is an error: its amounts cannot be read";
    check
      (Result.is_error
         (Keyed.of_yojson (fun json -> Ok json) (`Assoc [("a", `Float 1.); ("a", `Float 2.)])))
      "a repeated key is an error"

let test_more_request_bodies () =
  printf "\n[Request] options and the other endpoints\n";
  let equals msg actual expected =
    check_string ~expected (Yojson.Safe.to_string actual) msg
  in
  let sell = Rest.Sell.Base_units "5" in
    equals
      "quote with every option"
      (Rest.Body.quote
         ~chain_id:1
         ~token_in:"0xa"
         ~token_out:"0xb"
         ~sell
         ~decimals:6
         ~slippage_bps:30
         ~integrator:"me"
         ~include_unexecutable:true
         ~venue_filter:(Rest.Venue_filter.Include ["uniswap-v4"])
         ())
      {|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amountIn":"5","decimals":6,"slippageBps":30,"integrator":"me","includeUnexecutable":true,"includeVenues":["uniswap-v4"]}|};
    equals
      "swap excluding venues"
      (Rest.Body.swap
         ~chain_id:1
         ~token_in:"0xa"
         ~token_out:"0xb"
         ~sell
         ~taker:"0xc"
         ~venue_filter:(Rest.Venue_filter.Exclude ["curve"])
         ())
      {|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amountIn":"5","excludeVenues":["curve"],"taker":"0xc"}|};
    equals
      "cross-chain quote"
      (Rest.Body.cross_chain_quote
         ~chain_id:1
         ~to_chain_id:8453
         ~token_in:"0xa"
         ~token_out:"0xb"
         ~sell
         ~recipient:"0xc"
         ())
      {|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amountIn":"5","toChainId":8453,"recipient":"0xc"}|};
    equals
      "build"
      (Rest.Body.build ~quote_id:"q" ~recipient:"0xc" ~deadline_secs:60 ())
      {|{"quoteId":"q","recipient":"0xc","deadlineSecs":60}|};
    equals
      "stablecoin quote has no taker"
      (Rest.Body.stablecoin
         ~chain_id:1
         ~token_in:"0xa"
         ~token_out:"0xb"
         ~sell
         ~max_par_deviation_bps:12.5
         ())
      {|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amountIn":"5","maxParDeviationBps":12.5}|};
    equals
      "rwa swap"
      (Rest.Body.rwa
         ~chain_id:1
         ~token_in:"0xa"
         ~token_out:"0xb"
         ~sell
         ~taker:"0xc"
         ~deadline_secs:60
         ~allow_unreferenced:true
         ())
      {|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amountIn":"5","allowUnreferenced":true,"taker":"0xc","deadlineSecs":60}|};
    equals
      "bundle"
      (Rest.Body.multi_quote
         ~chain_id:1
         ~hub:"0xh"
         ~sells:[{token= "0xa"; amount= sell}; {token= "0xb"; amount= Human "1.5"}]
         ~buys:[{token= "0xc"; bps= 10000}]
         ())
      {|{"chainId":1,"hub":"0xh","sells":[{"token":"0xa","amountIn":"5"},{"token":"0xb","amount":"1.5"}],"buys":[{"token":"0xc","bps":10000}]}|};
    equals
      "bundle build"
      (Rest.Body.multi_build ~multi_quote_id:"m" ~recipient:"0xc" ~pull:Permit2 ())
      {|{"multiQuoteId":"m","recipient":"0xc","pull":"permit2"}|};
    equals
      "cross-chain bundle"
      (Rest.Body.multi_cross_quote
         ~from_chain_id:1
         ~to_chain_id:8453
         ~corridor:"USDC"
         ~amount:"9"
         ~buys:[{token= "0xc"; bps= 10000}]
         ~recipient:"0xd"
         ())
      {|{"fromChainId":1,"toChainId":8453,"corridor":"USDC","amount":"9","buys":[{"token":"0xc","bps":10000}],"recipient":"0xd"}|};
    equals
      "cross-chain bundle build"
      (Rest.Body.multi_cross_build ~multi_quote_id:"m" ~recipient:"0xc" ~source_quote_id:"s" ())
      {|{"multiQuoteId":"m","recipient":"0xc","sourceQuoteId":"s"}|};
    List.iter
      [ ("", false)
      ; ("order-1", true)
      ; ("has space", false)
      ; ("line\nbreak", false)
      ; (String.make 128 'k', true)
      ; (String.make 129 'k', false) ]
      ~f:(fun (key, valid) ->
        check
          (Bool.equal valid (Result.is_ok (Rest.Idempotency_key.of_string key)))
          (sprintf
             "idempotency key of %d bytes is %s"
             (String.length key)
             (match valid with
              | true -> "accepted"
              | false -> "refused")))

let test_blank_keys () =
  printf "\n[Config] a blank key is no key\n";
  List.iter [""; "  "; "\n"] ~f:(fun api_key ->
    let (module C) = Lcx_liberty.Cfg.of_chain_id ~api_key 1 in
      check (Option.is_none C.api_key) (sprintf "%S is no key" api_key));
  let (module C) = Lcx_liberty.Cfg.of_chain_id ~api_key:" k\n" 1 in
    check
      (Option.equal String.equal C.api_key (Some "k"))
      "whitespace around a key is dropped";
    check Time_ns.Span.(C.timeout > zero) "requests have a deadline"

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
  test_uniswap_v4 ();
  test_native_labels ();
  test_errors ();
  test_error_details ();
  test_error_size ();
  test_nullable_tokens ();
  test_chain_fields ();
  test_unsigned_transactions ();
  test_captured_endpoints ();
  test_round_trips ();
  test_swap_history_row ();
  test_open_variants ();
  test_more_request_bodies ();
  test_blank_keys ();
  exit (summary ())
