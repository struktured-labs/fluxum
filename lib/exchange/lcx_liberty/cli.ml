open Core
open Async
module Types = Rest.Types

(* ============================================================ *)
(* Text output *)
(* ============================================================ *)

let lines = String.concat ~sep:"\n"
let or_na to_string = Option.value_map ~default:"n/a" ~f:to_string
let text = or_na Fn.id
let number = or_na (sprintf "%.10g")
let integer = or_na Int.to_string
let labels = String.concat ~sep:", "

let flags named =
  match List.filter_map named ~f:(fun (name, set) -> Option.some_if set name) with
  | [] -> ""
  | set -> sprintf " [%s]" (labels set)

let describe_hop (hop : Types.hop) =
  let pool = text (Types.hop_pool hop) in
    match hop.dex with
    | "" -> pool
    | dex -> sprintf "%s:%s" dex pool

let describe_quote (q : Types.quote) =
  let split =
    match Types.route_split q with
    | Error e -> [sprintf "  split: unavailable (%s)" e]
    | Ok legs ->
      List.mapi legs ~f:(fun i ((leg : Types.route), share) ->
        sprintf
          "  leg %d: %5.1f%% in=%s out=%s via %s"
          (i + 1)
          (share *. 100.)
          leg.amountIn
          leg.amountOut
          (List.map leg.hops ~f:describe_hop |> String.concat ~sep:" -> "))
  in
    lines
      ([ sprintf "quote %s on chain %d at block %d" q.quoteId q.chainId q.blockNumber
       ; sprintf "  in:  %s of %s" q.input.amount q.input.token
       ; sprintf
           "  out: %s of %s (min %s)"
           q.output.amount
           q.output.token
           q.output.minimumAmount
       ; sprintf
           "  price impact: %s%%  gas: %s USD  slippage: %d bps"
           (number q.priceImpactPct)
           (number q.gasFeeUSD)
           q.slippageBps
       ; sprintf "  venues: %s" (labels q.venues)
       ; sprintf "  spender: %s" (text q.spender)
       ; sprintf
           "  expires at %d%s"
           q.expiresAt
           (flags [("index was behind chain head", q.stale)]) ]
       @ split)

let describe_call (call : Types.call) =
  lines
    [ "unsigned transaction (nothing was signed or sent)"
    ; sprintf "  to:    %s" call.to_
    ; sprintf "  value: %s" call.value
    ; sprintf "  data:  %s" call.data ]

let describe_simulation label simulation =
  Option.to_list simulation
  |> List.map ~f:(fun (s : Types.simulation) ->
    sprintf
      "  %s: %s%s"
      label
      s.status
      (Option.value_map s.why ~default:"" ~f:(sprintf " (%s)")))

let describe_transaction (t : Types.transaction) =
  match t.call with
  | None -> "no transaction: LCX has no router on this chain"
  | Some call ->
    lines
      ([ describe_call call
       ; sprintf "  minimum out: %s  deadline: %s" (text t.minAmountOut) (text t.deadline) ]
       @ describe_simulation "simulation" t.simulation)

let describe_swap (s : Types.swap) =
  lines [describe_quote s.quote; describe_transaction s.transaction]

let describe_health (h : Types.health) = sprintf "status: %s" h.status

let describe_readiness (r : Types.readiness) =
  lines
    (sprintf "ready: %b" r.ready
     :: List.map (Types.Keyed.to_alist r.chains) ~f:(fun (chain_id, (c : Types.chain_readiness)) ->
       sprintf
         "  chain %s: ready=%b block=%s pools=%s"
         chain_id
         c.ready
         (integer c.lastBlock)
         (integer c.poolCount)))

let describe_chain (c : Types.chain) =
  sprintf
    "%-6d %-12s %-5s %s%s"
    c.chainId
    c.key
    c.nativeSymbol
    (match c.available, c.unavailableReason with
     | true, _ -> "available"
     | false, reason -> sprintf "unavailable (%s)" (text reason))
    (flags
       [ ("degraded", Option.value c.degraded ~default:false)
       ; ("no router", not (Option.value c.routerDeployed ~default:true))
       ; ("native coin is a token", c.nativeIsToken) ])

let describe_token (t : Types.token) =
  sprintf
    "%s %s decimals=%s depth=%s USD%s"
    t.address
    (text t.symbol)
    (integer t.decimals)
    (number t.depthUsd)
    (flags
       [ ("listed", Option.value t.listed ~default:false)
       ; ("thin liquidity", Option.value t.thinLiquidity ~default:false) ])

let describe_tokens_page (page : Types.tokens_page) =
  let next =
    match page.hasMore, page.nextOffset with
    | true, Some offset -> [sprintf "more: --offset %d" offset]
    | true, None | false, _ -> []
  in
    lines (List.map page.tokens ~f:describe_token @ next)

let describe_venue (v : Types.venue) = sprintf "%-24s %s" v.key v.name

let describe_usage (u : Types.usage) =
  lines
    [ sprintf "plan: %s" u.planLabel
    ; sprintf
        "rate limit: %d per second, %d per minute"
        u.rateLimit.perSecond
        u.rateLimit.perMinute
    ; sprintf
        "calls this month: %s used of %s, %s left"
        (integer u.callsUsed)
        (integer u.monthlyCalls)
        (integer u.callsRemaining) ]

let describe_plan (p : Types.plan) =
  sprintf
    "%-12s %d/s %d/min  calls/month=%s  USD/month=%s%s"
    p.code
    p.rps
    p.rpm
    (integer p.monthlyCalls)
    (number p.usdMonthly)
    (flags [("custom", p.custom)])

let describe_stats (s : Types.stats) =
  sprintf
    "%d chains, %d pools, %d tokens, %d venues; swap fee %d bps"
    s.chains
    s.pools
    s.tokens
    s.venues
    s.swapFeeBps

let describe_price (p : Types.price) =
  match p.usd with
  | None -> sprintf "no price: %s" (text p.reason)
  | Some usd ->
    sprintf
      "%.10g USD (24h %s, from %s)%s"
      usd
      (or_na (fun ratio -> sprintf "%+.2f%%" (100. *. ratio)) p.change24h)
      (text p.source)
      (flags [("stale", p.stale)])

let describe_price_batch (b : Types.price_batch) =
  lines
    (List.map (Types.Keyed.to_alist b.prices) ~f:(fun (token, usd) ->
       let stale = Option.value (Types.Keyed.find b.staleByToken token) ~default:false in
         sprintf "%s %.10g USD%s" token usd (flags [("stale", stale)])))

let describe_historic_price (p : Types.historic_price) =
  sprintf "%s on %s: %s USD" p.token p.day (number p.usd)

let describe_allowance (a : Types.allowance) =
  lines
    [ sprintf "approval needed: %b" a.required
    ; sprintf "  spender:   %s" (text a.spender)
    ; sprintf "  allowance: %s" (text a.allowance)
    ; sprintf
        "  amount:    %s%s"
        (text a.amount)
        (Option.value_map a.reason ~default:"" ~f:(sprintf " (%s)")) ]

let describe_typed_data (p : Types.typed_data) =
  lines
    [ sprintf "unsigned %s typed data (nothing was signed)" p.primaryType
    ; Yojson.Safe.pretty_to_string (Types.typed_data_to_yojson p) ]

let describe_cross_quote (r : Types.Cross_chain.quote_response) =
  let open Types.Cross_chain in
  let describe_leg = function
    | Bridge leg ->
      sprintf
        "  bridge %s over %s: %s -> %s (min %s)"
        leg.corridor
        leg.adapter
        leg.amountIn
        leg.out
        leg.minOut
    | Swap leg ->
      sprintf
        "  swap on chain %d: %s -> %s (min %s)"
        leg.chainId
        leg.amountIn
        leg.out
        leg.minOut
  in
  let describe (q : quote) =
    lines
      ([ sprintf
           "quote %s, chain %d to %d, %s"
           q.quoteId
           q.fromChainId
           q.toChainId
           (Shape.to_wire q.shape)
       ; sprintf "  in:  %s of %s" q.amountIn q.tokenIn
       ; sprintf "  out: %s of %s (min %s)" q.endToEndOut q.tokenOut q.endToEndMinOut
       ; sprintf
           "  about %s seconds, trust: %s, expires at %d"
           (number q.etaSec)
           (Trust_tier.to_wire q.trustTier)
           q.expiresAt ]
       @ List.map q.legs ~f:describe_leg)
  in
    lines
      [ describe r.quote
      ; sprintf
          "%d alternatives, %d routes rejected"
          (List.length r.alternatives)
          (List.length r.rejected) ]

let describe_approval (a : Types.Cross_chain.approval) =
  sprintf "  approve first: %s for %s" a.target a.amount

let describe_cross_build (b : Types.Cross_chain.build) =
  lines
    ([ describe_call b.transactionRequest
     ; sprintf "  transfer: %s over %s" b.transferId b.adapter
     ; sprintf "  minimum out on chain %d: %s" b.toChainId b.endToEndMinOut ]
     @ List.map (Option.to_list b.approval) ~f:describe_approval)

let describe_transfer (t : Types.Bridge.transfer) =
  sprintf
    "%s %s over %s, chain %s to %s%s"
    (text (Option.first_some t.transferId t.intentId))
    (Types.Bridge.State.to_wire t.state)
    t.adapter
    (integer t.srcChainId)
    (integer t.dstChainId)
    (flags [("fallback", t.fallback)])

let more_by_cursor cursor =
  Option.to_list cursor |> List.map ~f:(sprintf "more: --cursor %s")

let describe_transfers (page : Types.Bridge.transfers_page) =
  match page.transfers with
  | [] -> "no transfers"
  | transfers ->
    lines (List.map transfers ~f:describe_transfer @ more_by_cursor page.nextCursor)

let describe_bridge_health (h : Types.Bridge.health) =
  lines
    (sprintf
       "enabled: %b  overdue: %d  needing attention: %d"
       h.enabled
       h.overdueOurs
       h.attentionOurs
     :: List.map (Types.Keyed.to_alist h.chains) ~f:(fun (chain_id, c) ->
       sprintf
         "  chain %s: %s blocks behind%s"
         chain_id
         (integer c.lagBlocks)
         (flags [("breaker open", c.breakerOpen)])))

let describe_multi_quote (q : Types.Multi.quote) =
  let describe_leg side (leg : Types.Multi.leg) =
    match leg.error with
    | Some e -> sprintf "  %s %s: %s (%s)" side leg.token e.message e.code
    | None ->
      sprintf
        "  %s %s: %s -> %s (min %s)"
        side
        leg.token
        leg.amountIn
        (text leg.amountOut)
        (text leg.minimumAmount)
  in
    lines
      (sprintf
         "bundle %s through %s: %s expected, %s guaranteed, expires at %d"
         q.multiQuoteId
         q.hub
         q.hubExpected
         q.hubFloor
         q.expiresAt
       :: (List.map q.sells ~f:(describe_leg "sell")
           @ List.map q.buys ~f:(describe_leg "buy")))

let describe_multi_build (b : Types.Multi.build) =
  let signature =
    match b.permit2 with
    | None -> []
    | Some _ -> ["  the calldata has no Permit2 signature yet: see --json"]
  in
    lines
      ([describe_call b.transactionRequest]
       @ describe_simulation "simulation" b.simulation
       @ signature
       @ List.map b.tokens ~f:(fun t ->
         sprintf
           "  %s: %s%s"
           t.token
           (Types.Multi.Token_status.to_wire t.state)
           (Option.value_map t.approveTarget ~default:"" ~f:(sprintf ", approve %s")))
       @ List.map b.skipped ~f:(fun s -> sprintf "  skipped %s: %s" s.token s.message))

let describe_corridors (c : Types.Multi.corridors) =
  match c.corridors with
  | [] -> "nothing can cross between these chains"
  | corridors ->
    lines
      (List.map corridors ~f:(fun (corridor : Types.Multi.corridor) ->
         sprintf "%-6s %s -> %s" corridor.asset corridor.from corridor.to_))

let describe_cross_outputs outputs =
  List.map outputs ~f:(fun (o : Types.Multi.cross_output) ->
    sprintf "  %s: %s (min %s)" o.token (text o.amount) (text o.minimumAmount))

let describe_multi_cross_quote (q : Types.Multi.cross_quote) =
  lines
    (sprintf
       "bundle %s, chain %d to %d over %s: %s delivered, expires at %d"
       q.multiQuoteId
       q.fromChainId
       q.toChainId
       q.bridge.adapter
       q.delivered
       q.expiresAt
     :: describe_cross_outputs q.outputs)

let describe_multi_cross_build (b : Types.Multi.cross_build) =
  lines
    ((describe_call b.transactionRequest
      :: describe_simulation "destination simulation" b.dstDryRun)
     @ List.map (Option.to_list b.approval) ~f:describe_approval
     @ describe_cross_outputs b.outputs)

let describe_coins (c : Types.Stablecoin.coins) =
  lines
    (List.concat_map c.chains ~f:(fun chain ->
       sprintf "chain %d (%s)" chain.chainId chain.chain
       :: List.map chain.coins ~f:(fun coin ->
         sprintf "  %s %s %s" coin.address coin.currency (text coin.symbol))))

let describe_par (v : Types.Stablecoin.verdict) =
  sprintf
    "  %s to %s: %+g bps from par (limit %g), at least %s out"
    v.currencyIn
    v.currencyOut
    v.parDeviationBps
    v.maxParDeviationBps
    v.minOut

let describe_stablecoin_quote (r : Types.Stablecoin.quote_response) =
  lines [describe_quote r.quote; describe_par r.stablecoin]

let describe_stablecoin_swap (r : Types.Stablecoin.swap_response) =
  lines
    [describe_quote r.quote; describe_par r.stablecoin; describe_transaction r.transaction]

let describe_rwa_assets (r : Types.Rwa.assets) =
  lines
    (sprintf "US equities open: %b" r.usEquitiesOpen
     :: List.concat_map r.chains ~f:(fun chain ->
       sprintf "chain %d (%s)" chain.chainId chain.chain
       :: List.map chain.assets ~f:(fun a ->
         sprintf
           "  %s %s (%s) reference=%s USD"
           a.address
           a.symbol
           (text a.category)
           (number (Option.map a.reference ~f:(fun reference -> reference.usd))))))

let describe_reference (v : Types.Rwa.verdict) =
  sprintf
    "  %s: %s bps from reference (limit %s), at least %s out"
    v.asset.symbol
    (number v.refDeviationBps)
    (number v.maxRefDeviationBps)
    v.minOut

let describe_rwa_quote (r : Types.Rwa.quote_response) =
  lines [describe_quote r.quote; describe_reference r.rwa]

let describe_rwa_swap (r : Types.Rwa.swap_response) =
  lines
    [describe_quote r.quote; describe_reference r.rwa; describe_transaction r.transaction]

let describe_swaps (page : Types.Swap_history.page) =
  let partial =
    List.filter page.coverage ~f:(fun c -> not c.complete)
    |> List.map ~f:(fun (c : Types.Swap_history.coverage) -> Int.to_string c.chainId)
  in
  let coverage =
    match partial with
    | [] -> []
    | chains -> [sprintf "history is still incomplete on chains %s" (labels chains)]
  in
  let rows =
    match page.swaps with
    | [] -> ["no swaps"]
    | swaps ->
      List.map swaps ~f:(fun (row : Types.Swap_history.row) ->
        sprintf
          "%d chain %d %s: %s of %s -> %s of %s (%s)"
          row.blockTime
          row.chainId
          row.txHash
          (text row.amountIn)
          (text row.tokenIn)
          (text row.amountOut)
          (text row.tokenOut)
          row.status)
  in
    lines (rows @ more_by_cursor page.nextCursor @ coverage)

let describe_swaps_health (h : Types.Swap_history.health) =
  lines
    (sprintf "enabled: %b" h.enabled
     :: List.map h.chains ~f:(fun c ->
       sprintf
         "  chain %d: %s blocks left to backfill%s"
         c.chainId
         (integer c.backfillRemainingBlocks)
         (flags [("complete", c.backfillComplete)])))

(* ============================================================ *)
(* Flags *)
(* ============================================================ *)

module Flags = struct
  open Command.Param

  let json = flag "--json" no_arg ~doc:" print the decoded response as JSON"

  let cfg =
    flag "--chain-id" (optional_with_default 1 int) ~doc:"INT EVM chain ID (default 1)"
    |> map ~f:(fun chain_id -> Cfg.of_chain_id chain_id)

  let only_chain =
    flag "--chain-id" (optional int) ~doc:"INT EVM chain ID (default: all chains)"

  let to_chain_id = flag "--to-chain-id" (required int) ~doc:"INT chain to deliver on"
  let token = flag "--token" (required string) ~doc:"ADDR token contract"
  let token_in = flag "--token-in" (required string) ~doc:"ADDR token to sell"
  let token_out = flag "--token-out" (required string) ~doc:"ADDR token to buy"

  let sell =
    choose_one
      [ flag "--amount-in" (optional string) ~doc:"UNITS amount in base units"
        |> map ~f:(Option.map ~f:(fun units -> Rest.Sell.Base_units units))
      ; flag "--amount" (optional string) ~doc:"DEC amount in human units"
        |> map ~f:(Option.map ~f:(fun amount -> Rest.Sell.Human amount)) ]
      ~if_nothing_chosen:Raise

  let slippage_bps =
    flag "--slippage-bps" (optional int) ~doc:"INT slippage tolerance (LCX's default unless given)"

  let deadline_secs =
    flag "--deadline-secs" (optional int) ~doc:"INT seconds the calldata stays valid"

  let decimals =
    flag "--decimals" (optional int) ~doc:"INT decimals of a token LCX does not index"

  let integrator =
    flag "--integrator" (optional string) ~doc:"ID integrator whose fee applies"

  let taker = flag "--taker" (required string) ~doc:"ADDR wallet that will send the swap"
  let recipient = flag "--recipient" (required string) ~doc:"ADDR wallet to deliver to"
  let limit = flag "--limit" (optional int) ~doc:"INT rows per page"
  let cursor = flag "--cursor" (optional string) ~doc:"CURSOR continue an earlier page"

  let venue_filter =
    let venues name ~doc filter =
      flag name (optional (Arg_type.comma_separated string)) ~doc
      |> map ~f:(Option.map ~f:filter)
    in
      choose_one
        [ venues
            "--exclude-venues"
            ~doc:"KEYS venues to avoid, comma-separated"
            (fun keys -> Rest.Venue_filter.Exclude keys)
        ; venues
            "--include-venues"
            ~doc:"KEYS only venues to use, comma-separated"
            (fun keys -> Rest.Venue_filter.Include keys) ]
        ~if_nothing_chosen:Return_none

  let token_and ~what of_string =
    Arg_type.create (fun arg ->
      match String.lsplit2 arg ~on:'=' with
      | Some (token, value) when not (String.is_empty token) -> of_string ~token value
      | Some _ | None -> failwithf "%S must be ADDR=%s" arg what ())

  let sells =
    let sell =
      token_and ~what:"UNITS" (fun ~token units ->
        {Rest.Bundle.token; amount= Rest.Sell.Base_units units})
    in
      flag
        "--sell"
        (one_or_more_as_list sell)
        ~doc:"ADDR=UNITS token to sell and its base units, repeatable"

  let buy =
    token_and ~what:"BPS" (fun ~token bps ->
      {Rest.Bundle.token; bps= Int.of_string bps})

  let buy_doc = "ADDR=BPS token to buy and its share, repeatable; shares sum to 10000"
  let buys = flag "--buy" (listed buy) ~doc:buy_doc
  let some_buys = flag "--buy" (one_or_more_as_list buy) ~doc:buy_doc

  let idempotency_key =
    let key =
      Arg_type.create (fun arg ->
        Rest.Idempotency_key.of_string arg |> Result.ok_or_failwith)
    in
      flag
        "--idempotency-key"
        (optional key)
        ~doc:"KEY repeat a request without building it twice"

  let set name ~doc = flag name (no_arg_some true) ~doc
end

(* ============================================================ *)
(* Commands *)
(* ============================================================ *)

let fail ~name e =
  eprintf "lcx-liberty %s failed: %s\n" name (Rest.Error.to_string e);
  exit 1

(** A subcommand around one call: the result goes to stdout as text or JSON; a
    failure goes to stderr and the process exits 1. *)
let command ?group name ~summary ~to_yojson ~describe call =
  let full_name = Option.to_list group @ [name] |> String.concat ~sep:" " in
  ( name
  , Command.async
      ~summary
      (let%map_open.Command json = Flags.json
       and call = call in
         fun () ->
           match%bind call () with
           | Error e -> fail ~name:full_name e
           | Ok value ->
             print_endline
               (match json with
                | true -> Yojson.Safe.pretty_to_string (to_yojson value)
                | false -> describe value);
             Deferred.unit) )

let list_to_yojson to_yojson values = `List (List.map values ~f:to_yojson)
let describe_list describe values = lines (List.map values ~f:describe)

(** A call that takes nothing but a config. *)
let simple cfg call =
  Command.Param.map cfg ~f:(fun cfg () -> call cfg)

(** For endpoints that do not look at the chain. *)
let any_chain = Command.Param.return (module Cfg.Ethereum : Cfg.S)

let health_command =
  command
    "health"
    ~summary:"Service status (no key needed)"
    ~to_yojson:Types.health_to_yojson
    ~describe:describe_health
    (simple any_chain Rest.health)

let ready_command =
  command
    "ready"
    ~summary:"Which chains are ready to quote (no key needed)"
    ~to_yojson:Types.readiness_to_yojson
    ~describe:describe_readiness
    (simple any_chain Rest.ready)

let chains_command =
  command
    "chains"
    ~summary:"Chains LCX quotes on"
    ~to_yojson:(list_to_yojson Types.chain_to_yojson)
    ~describe:(describe_list describe_chain)
    (simple any_chain Rest.chains)

let venues_command =
  command
    "venues"
    ~summary:"Venue keys a quote can include or exclude"
    ~to_yojson:(list_to_yojson Types.venue_to_yojson)
    ~describe:(describe_list describe_venue)
    (simple Flags.cfg Rest.venues)

let usage_command =
  command
    "usage"
    ~summary:"This key's plan, limits and calls used"
    ~to_yojson:Types.usage_to_yojson
    ~describe:describe_usage
    (simple any_chain Rest.usage)

let plans_command =
  command
    "plans"
    ~summary:"API plans and their limits"
    ~to_yojson:(list_to_yojson Types.plan_to_yojson)
    ~describe:(describe_list describe_plan)
    (simple any_chain Rest.plans)

let stats_command =
  command
    "stats"
    ~summary:"How many pools, tokens and venues LCX indexes"
    ~to_yojson:Types.stats_to_yojson
    ~describe:describe_stats
    (simple any_chain Rest.stats)

let tokens_command =
  command
    "tokens"
    ~summary:"Indexed tokens, deepest first"
    ~to_yojson:Types.tokens_page_to_yojson
    ~describe:describe_tokens_page
    (let%map_open.Command cfg = Flags.cfg
     and search =
       flag "--search" (optional string) ~doc:"TEXT symbol, name or address to match"
     and offset = flag "--offset" (optional int) ~doc:"INT first row (default 0)"
     and limit = Flags.limit
     and all =
       flag
         "--all"
         (optional int)
         ~doc:"MAX follow the pages, up to this many tokens; ignores --offset and --limit"
     in
       fun () ->
         match all with
         | None -> Rest.tokens cfg ?search ?offset ?limit ()
         | Some max_tokens ->
           Rest.all_tokens cfg ?search ~max_tokens ()
           >>| Result.map ~f:(fun ({tokens; next_offset} : Rest.Token_listing.t) ->
             { Types.tokens
             ; offset= 0
             ; limit= None
             ; hasMore= Option.is_some next_offset
             ; nextOffset= next_offset }))

let price_command =
  command
    "price"
    ~summary:"USD price of one token"
    ~to_yojson:Types.price_to_yojson
    ~describe:describe_price
    (let%map_open.Command cfg = Flags.cfg
     and token = Flags.token in
       fun () -> Rest.price cfg ~token)

let prices_command =
  command
    "prices"
    ~summary:"USD prices of several tokens"
    ~to_yojson:Types.price_batch_to_yojson
    ~describe:describe_price_batch
    (let%map_open.Command cfg = Flags.cfg
     and tokens =
       flag
         "--token"
         (one_or_more_as_list string)
         ~doc:"ADDR token contract, repeatable"
     in
       fun () -> Rest.prices cfg ~tokens)

let price_history_command =
  command
    "price-history"
    ~summary:"USD close of one token on a past day"
    ~to_yojson:Types.historic_price_to_yojson
    ~describe:describe_historic_price
    (let%map_open.Command cfg = Flags.cfg
     and token = Flags.token
     and day = flag "--day" (required date) ~doc:"DATE yyyy-mm-dd, UTC" in
       fun () -> Rest.price_history cfg ~token ~day)

let allowance_command =
  command
    "allowance"
    ~summary:"Whether a wallet must approve a token before swapping"
    ~to_yojson:Types.allowance_to_yojson
    ~describe:describe_allowance
    (let%map_open.Command cfg = Flags.cfg
     and token = Flags.token
     and taker = Flags.taker
     and amount =
       flag "--amount-in" (required string) ~doc:"UNITS amount to swap, in base units"
     in
       fun () -> Rest.allowance cfg ~token ~taker ~amount)

let permit_command =
  command
    "permit"
    ~summary:"Unsigned EIP-2612 permit for a token"
    ~to_yojson:Types.typed_data_to_yojson
    ~describe:describe_typed_data
    (let%map_open.Command cfg = Flags.cfg
     and token = Flags.token
     and owner = flag "--owner" (required string) ~doc:"ADDR wallet that would sign" in
       fun () -> Rest.permit cfg ~token ~owner)

let quote_command =
  command
    "quote"
    ~summary:"Read-only LCX Liberty quote"
    ~to_yojson:Types.quote_to_yojson
    ~describe:describe_quote
    (let%map_open.Command cfg = Flags.cfg
     and token_in = Flags.token_in
     and token_out = Flags.token_out
     and sell = Flags.sell
     and slippage_bps = Flags.slippage_bps
     and decimals = Flags.decimals
     and integrator = Flags.integrator
     and venue_filter = Flags.venue_filter
     and include_unexecutable =
       Flags.set
         "--include-unexecutable"
         ~doc:" also return a quote whose price impact is too high to build"
     in
       fun () ->
         Rest.quote
           cfg
           ~token_in
           ~token_out
           ~sell
           ?decimals
           ?slippage_bps
           ?integrator
           ?include_unexecutable
           ?venue_filter
           ())

let swap_command =
  command
    "swap"
    ~summary:"Quote plus its unsigned transaction; signs and sends nothing"
    ~to_yojson:Types.swap_to_yojson
    ~describe:describe_swap
    (let%map_open.Command cfg = Flags.cfg
     and token_in = Flags.token_in
     and token_out = Flags.token_out
     and sell = Flags.sell
     and taker = Flags.taker
     and slippage_bps = Flags.slippage_bps
     and deadline_secs = Flags.deadline_secs
     and decimals = Flags.decimals
     and integrator = Flags.integrator
     and venue_filter = Flags.venue_filter in
       fun () ->
         Rest.swap
           cfg
           ~token_in
           ~token_out
           ~sell
           ~taker
           ?decimals
           ?slippage_bps
           ?deadline_secs
           ?integrator
           ?venue_filter
           ())

let quote_id = Command.Param.(flag "--quote-id" (required string) ~doc:"ID quote to build")

let build_command =
  command
    "build"
    ~summary:"Unsigned transaction for an earlier quote; signs and sends nothing"
    ~to_yojson:Types.transaction_to_yojson
    ~describe:describe_transaction
    (let%map_open.Command quote_id = quote_id
     and recipient = Flags.recipient
     and slippage_bps = Flags.slippage_bps
     and deadline_secs = Flags.deadline_secs
     and cfg = any_chain in
       fun () -> Rest.build cfg ~quote_id ~recipient ?slippage_bps ?deadline_secs ())

let cross_quote_command =
  command
    "cross-quote"
    ~summary:"Quote that ends on another chain"
    ~to_yojson:Types.Cross_chain.quote_response_to_yojson
    ~describe:describe_cross_quote
    (let%map_open.Command cfg = Flags.cfg
     and to_chain_id = Flags.to_chain_id
     and token_in = Flags.token_in
     and token_out = Flags.token_out
     and sell = Flags.sell
     and recipient = Flags.recipient
     and slippage_bps = Flags.slippage_bps
     and decimals = Flags.decimals
     and integrator = Flags.integrator in
       fun () ->
         Rest.Cross_chain.quote
           cfg
           ~to_chain_id
           ~token_in
           ~token_out
           ~sell
           ~recipient
           ?decimals
           ?slippage_bps
           ?integrator
           ())

let cross_build_command =
  command
    "cross-build"
    ~summary:"Unsigned source transaction for a cross-chain quote; sends nothing"
    ~to_yojson:Types.Cross_chain.build_to_yojson
    ~describe:describe_cross_build
    (let%map_open.Command quote_id = quote_id
     and recipient = Flags.recipient
     and slippage_bps = Flags.slippage_bps
     and deadline_secs = Flags.deadline_secs
     and cfg = any_chain in
       fun () ->
         Rest.Cross_chain.build cfg ~quote_id ~recipient ?slippage_bps ?deadline_secs ())

let bridge_command =
  let transfers =
    command
      ~group:"bridge"
      "transfers"
      ~summary:"Cross-chain transfers of a wallet"
      ~to_yojson:Types.Bridge.transfers_page_to_yojson
      ~describe:describe_transfers
      (let%map_open.Command wallet =
         flag "--wallet" (required string) ~doc:"ADDR sender or recipient"
       and limit = Flags.limit
       and cursor = Flags.cursor
       and cfg = any_chain in
         fun () -> Rest.Cross_chain.transfers cfg ~wallet ?limit ?cursor ())
  in
  let transfer =
    command
      ~group:"bridge"
      "transfer"
      ~summary:"One cross-chain transfer"
      ~to_yojson:Types.Bridge.transfer_to_yojson
      ~describe:describe_transfer
      (let%map_open.Command id =
         flag "--id" (required string) ~doc:"ID transfer ID from cross-build"
       and cfg = any_chain in
         fun () -> Rest.Cross_chain.transfer cfg ~id)
  in
  let health =
    command
      ~group:"bridge"
      "health"
      ~summary:"State of the bridge tracker"
      ~to_yojson:Types.Bridge.health_to_yojson
      ~describe:describe_bridge_health
      (simple any_chain Rest.Cross_chain.health)
  in
    ( "bridge"
    , Command.group ~summary:"Track cross-chain transfers" [transfers; transfer; health] )

let multi_command =
  let multi_quote_id =
    Command.Param.(flag "--multi-quote-id" (required string) ~doc:"ID bundle to build")
  in
  let quote =
    command
      ~group:"multi"
      "quote"
      ~summary:"Sell several tokens into a hub token, and buy several with it"
      ~to_yojson:Types.Multi.quote_to_yojson
      ~describe:describe_multi_quote
      (let%map_open.Command cfg = Flags.cfg
       and hub = flag "--hub" (required string) ~doc:"ADDR token every leg goes through"
       and sells = Flags.sells
       and buys = Flags.buys
       and slippage_bps = Flags.slippage_bps
       and venue_filter = Flags.venue_filter in
         fun () -> Rest.Multi.quote cfg ~hub ~sells ~buys ?slippage_bps ?venue_filter ())
  in
  let build =
    command
      ~group:"multi"
      "build"
      ~summary:"Unsigned transaction for a bundle; signs and sends nothing"
      ~to_yojson:Types.Multi.build_to_yojson
      ~describe:describe_multi_build
      (let%map_open.Command multi_quote_id = multi_quote_id
       and recipient = Flags.recipient
       and taker =
         flag "--taker" (optional string) ~doc:"ADDR sender, when not the recipient"
       and permit2 =
         flag "--permit2" no_arg ~doc:" pull tokens by Permit2 signature, not allowance"
       and deadline_secs = Flags.deadline_secs
       and cfg = any_chain in
       let pull =
         match permit2 with
         | true -> Rest.Pull.Permit2
         | false -> Rest.Pull.Allowance
       in
         fun () ->
           Rest.Multi.build
             cfg
             ~multi_quote_id
             ~recipient
             ~pull
             ?taker
             ?deadline_secs
             ())
  in
  let corridors =
    command
      ~group:"multi"
      "corridors"
      ~summary:"Assets a bundle can cross between two chains as"
      ~to_yojson:Types.Multi.corridors_to_yojson
      ~describe:describe_corridors
      (let%map_open.Command cfg = Flags.cfg
       and to_chain_id = Flags.to_chain_id in
         fun () -> Rest.Multi.corridors cfg ~to_chain_id)
  in
  let xquote =
    command
      ~group:"multi"
      "xquote"
      ~summary:"Buy several tokens on another chain with a bridged amount"
      ~to_yojson:Types.Multi.cross_quote_to_yojson
      ~describe:describe_multi_cross_quote
      (let%map_open.Command cfg = Flags.cfg
       and to_chain_id = Flags.to_chain_id
       and corridor =
         flag
           "--corridor"
           (required string)
           ~doc:"ADDR source-chain address that corridors lists"
       and amount =
         flag "--amount-in" (required string) ~doc:"UNITS amount to bridge, in base units"
       and buys = Flags.some_buys
       and recipient = Flags.recipient
       and slippage_bps = Flags.slippage_bps in
         fun () ->
           Rest.Multi.cross_quote
             cfg
             ~to_chain_id
             ~corridor
             ~amount
             ~buys
             ~recipient
             ?slippage_bps
             ())
  in
  let xbuild =
    command
      ~group:"multi"
      "xbuild"
      ~summary:"Unsigned transaction for a cross-chain bundle; sends nothing"
      ~to_yojson:Types.Multi.cross_build_to_yojson
      ~describe:describe_multi_cross_build
      (let%map_open.Command multi_quote_id = multi_quote_id
       and recipient = Flags.recipient
       and source_quote_id =
         flag
           "--source-quote-id"
           (optional string)
           ~doc:"ID same-chain bundle to run before the bridge, in one transaction"
       and cfg = any_chain in
         fun () ->
           Rest.Multi.cross_build cfg ~multi_quote_id ~recipient ?source_quote_id ())
  in
    ( "multi"
    , Command.group
        ~summary:"Swap several tokens in one transaction"
        [quote; build; corridors; xquote; xbuild] )

let stablecoin_command =
  let max_par_deviation_bps =
    Command.Param.(
      flag
        "--max-par-deviation-bps"
        (optional float)
        ~doc:"FLOAT furthest the price may be from par")
  in
  let allow_off_peg =
    Flags.set "--allow-off-peg" ~doc:" quote a coin that has lost its peg"
  in
  let coins =
    command
      ~group:"stablecoin"
      "coins"
      ~summary:"Stablecoins LCX recognises"
      ~to_yojson:Types.Stablecoin.coins_to_yojson
      ~describe:describe_coins
      (let%map_open.Command chain_id = Flags.only_chain
       and cfg = any_chain in
         fun () -> Rest.Stablecoins.coins cfg ?chain_id ())
  in
  let quote =
    command
      ~group:"stablecoin"
      "quote"
      ~summary:"Stablecoin quote, checked against par"
      ~to_yojson:Types.Stablecoin.quote_response_to_yojson
      ~describe:describe_stablecoin_quote
      (let%map_open.Command cfg = Flags.cfg
       and token_in = Flags.token_in
       and token_out = Flags.token_out
       and sell = Flags.sell
       and slippage_bps = Flags.slippage_bps
       and integrator = Flags.integrator
       and max_par_deviation_bps = max_par_deviation_bps
       and allow_off_peg = allow_off_peg in
         fun () ->
           Rest.Stablecoins.quote
             cfg
             ~token_in
             ~token_out
             ~sell
             ?slippage_bps
             ?integrator
             ?max_par_deviation_bps
             ?allow_off_peg
             ())
  in
  let swap =
    command
      ~group:"stablecoin"
      "swap"
      ~summary:"Stablecoin quote plus its unsigned transaction; sends nothing"
      ~to_yojson:Types.Stablecoin.swap_response_to_yojson
      ~describe:describe_stablecoin_swap
      (let%map_open.Command cfg = Flags.cfg
       and token_in = Flags.token_in
       and token_out = Flags.token_out
       and sell = Flags.sell
       and taker = Flags.taker
       and slippage_bps = Flags.slippage_bps
       and deadline_secs = Flags.deadline_secs
       and integrator = Flags.integrator
       and max_par_deviation_bps = max_par_deviation_bps
       and allow_off_peg = allow_off_peg
       and idempotency_key = Flags.idempotency_key in
         fun () ->
           Rest.Stablecoins.swap
             cfg
             ~token_in
             ~token_out
             ~sell
             ~taker
             ?slippage_bps
             ?deadline_secs
             ?integrator
             ?max_par_deviation_bps
             ?allow_off_peg
             ?idempotency_key
             ())
  in
    ( "stablecoin"
    , Command.group ~summary:"Stablecoin swaps, checked against par" [coins; quote; swap] )

let rwa_command =
  let max_ref_deviation_bps =
    Command.Param.(
      flag
        "--max-ref-deviation-bps"
        (optional float)
        ~doc:"FLOAT furthest the price may be from the reference")
  in
  let allow_off_reference =
    Flags.set "--allow-off-reference" ~doc:" quote a price far from the reference"
  in
  let allow_unreferenced =
    Flags.set "--allow-unreferenced" ~doc:" quote an asset with no reference price"
  in
  let assets =
    command
      ~group:"rwa"
      "assets"
      ~summary:"Tokenized real-world assets LCX recognises"
      ~to_yojson:Types.Rwa.assets_to_yojson
      ~describe:describe_rwa_assets
      (let%map_open.Command chain_id = Flags.only_chain
       and category =
         flag "--category" (optional string) ~doc:"NAME such as stocks, etfs or treasury"
       and cfg = any_chain in
         fun () -> Rest.Rwa.assets cfg ?chain_id ?category ())
  in
  let quote =
    command
      ~group:"rwa"
      "quote"
      ~summary:"Real-world asset quote, checked against its reference price"
      ~to_yojson:Types.Rwa.quote_response_to_yojson
      ~describe:describe_rwa_quote
      (let%map_open.Command cfg = Flags.cfg
       and token_in = Flags.token_in
       and token_out = Flags.token_out
       and sell = Flags.sell
       and slippage_bps = Flags.slippage_bps
       and integrator = Flags.integrator
       and max_ref_deviation_bps = max_ref_deviation_bps
       and allow_off_reference = allow_off_reference
       and allow_unreferenced = allow_unreferenced in
         fun () ->
           Rest.Rwa.quote
             cfg
             ~token_in
             ~token_out
             ~sell
             ?slippage_bps
             ?integrator
             ?max_ref_deviation_bps
             ?allow_off_reference
             ?allow_unreferenced
             ())
  in
  let swap =
    command
      ~group:"rwa"
      "swap"
      ~summary:"Real-world asset quote plus its unsigned transaction; sends nothing"
      ~to_yojson:Types.Rwa.swap_response_to_yojson
      ~describe:describe_rwa_swap
      (let%map_open.Command cfg = Flags.cfg
       and token_in = Flags.token_in
       and token_out = Flags.token_out
       and sell = Flags.sell
       and taker = Flags.taker
       and slippage_bps = Flags.slippage_bps
       and deadline_secs = Flags.deadline_secs
       and integrator = Flags.integrator
       and max_ref_deviation_bps = max_ref_deviation_bps
       and allow_off_reference = allow_off_reference
       and allow_unreferenced = allow_unreferenced
       and idempotency_key = Flags.idempotency_key in
         fun () ->
           Rest.Rwa.swap
             cfg
             ~token_in
             ~token_out
             ~sell
             ~taker
             ?slippage_bps
             ?deadline_secs
             ?integrator
             ?max_ref_deviation_bps
             ?allow_off_reference
             ?allow_unreferenced
             ?idempotency_key
             ())
  in
    ( "rwa"
    , Command.group
        ~summary:"Real-world asset swaps, checked against a reference price"
        [assets; quote; swap] )

let swaps_command =
  command
    "swaps"
    ~summary:"Swaps a wallet made through LCX routers, newest first"
    ~to_yojson:Types.Swap_history.page_to_yojson
    ~describe:describe_swaps
    (let%map_open.Command address =
       flag "--address" (required string) ~doc:"ADDR wallet to look up"
     and chain_id = Flags.only_chain
     and limit = Flags.limit
     and cursor = Flags.cursor
     and cfg = any_chain in
       fun () -> Rest.Swap_history.page cfg ~address ?chain_id ?limit ?cursor ())

let swaps_health_command =
  command
    "swaps-health"
    ~summary:"How far swap history has been indexed"
    ~to_yojson:Types.Swap_history.health_to_yojson
    ~describe:describe_swaps_health
    (simple any_chain Rest.Swap_history.health)

let command =
  Command.group
    ~summary:"LCX Liberty DEX Commands"
    ~readme:(fun () ->
      sprintf
        "Set %s first; only health and ready work without it. Swap and build\n\
         commands print unsigned transactions: nothing is signed or sent."
        Cfg.api_key_env_var)
    [ health_command
    ; ready_command
    ; chains_command
    ; venues_command
    ; usage_command
    ; plans_command
    ; stats_command
    ; tokens_command
    ; price_command
    ; prices_command
    ; price_history_command
    ; allowance_command
    ; permit_command
    ; quote_command
    ; swap_command
    ; build_command
    ; cross_quote_command
    ; cross_build_command
    ; bridge_command
    ; multi_command
    ; stablecoin_command
    ; rwa_command
    ; swaps_command
    ; swaps_health_command ]
