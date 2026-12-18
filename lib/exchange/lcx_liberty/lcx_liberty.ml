(** LCX Liberty DEX

    EVM DEX aggregator by LCX. One [POST /v1/quote] returns a priced route
    split across pools and pinned to a block; [POST /v1/swap] adds the
    unsigned calldata. The router enforces the minimum output on chain.

    This binding is read-only: it fetches quotes, routes, calldata, tokens
    and chains. It never signs or broadcasts a transaction.

    API Key:
    - Required for every endpoint (free tier available from LCX)
    - Set via the LCX_API_KEY environment variable

    @see <https://dex.lcx.com/docs> *)

open Core
open Async
module Cfg = Cfg
module Rest = Rest
module Fluxum_adapter = Fluxum_adapter

(** Human-readable summary of a quote: amounts, floor, block, split. *)
let describe_quote (q : Rest.Types.quote) =
  let split =
    match Rest.Types.route_split q with
    | Error e -> [sprintf "  split: unavailable (%s)" e]
    | Ok legs ->
      List.mapi legs ~f:(fun i ((leg : Rest.Types.route), share) ->
        let path =
          List.map leg.hops ~f:(fun (h : Rest.Types.hop) ->
            match h.dex with
            | "" -> h.pool
            | dex -> sprintf "%s:%s" dex h.pool)
          |> String.concat ~sep:" -> "
        in
          sprintf
            "  leg %d: %5.1f%% in=%s out=%s via %s"
            (i + 1)
            (share *. 100.)
            leg.amountIn
            leg.amountOut
            path)
  in
  let opt_float = Option.value_map ~default:"n/a" ~f:(sprintf "%g") in
    String.concat
      ~sep:"\n"
      ([ sprintf "quote %s on chain %d at block %d" q.quoteId q.chainId q.blockNumber
       ; sprintf "  in:  %s of %s" q.input.amount q.input.token
       ; sprintf "  out: %s of %s (min %s)" q.output.amount q.output.token q.output.minimumAmount
       ; sprintf
           "  price impact: %s%%  gas: %s USD  slippage: %d bps"
           (opt_float q.priceImpactPct)
           (opt_float q.gasFeeUSD)
           q.slippageBps
       ; sprintf "  venues: %s" (String.concat ~sep:", " q.venues)
       ; sprintf "  expires at %d%s" q.expiresAt (match q.stale with
           | true -> " (index was behind chain head)"
           | false -> "") ]
       @ split)

let quote_command : string * Command.t =
  ( "quote"
  , Command.async
      ~summary:"Read-only LCX Liberty quote (needs LCX_API_KEY)"
      (let%map_open.Command chain_id =
         flag "--chain-id" (optional_with_default 1 int) ~doc:"INT EVM chain ID (default 1)"
       and token_in = flag "--token-in" (required string) ~doc:"ADDR token to sell"
       and token_out = flag "--token-out" (required string) ~doc:"ADDR token to buy"
       and amount_in =
         flag "--amount-in" (optional string) ~doc:"UNITS amount in base units"
       and amount = flag "--amount" (optional string) ~doc:"DEC amount in human units"
       and slippage_bps =
         flag "--slippage-bps" (optional int) ~doc:"INT slippage tolerance (default 50)"
       in
         fun () ->
           let sell : Rest.Sell.t option =
             match amount_in, amount with
             | Some units, None -> Some (Rest.Sell.Base_units units)
             | None, Some human -> Some (Rest.Sell.Human human)
             | Some _, Some _ | None, None -> None
           in
             match sell with
             | None ->
               eprintf "Pass exactly one of --amount-in or --amount\n";
               Deferred.unit
             | Some sell ->
               Rest.quote (Cfg.of_chain_id chain_id) ~token_in ~token_out ~sell ?slippage_bps ()
               >>| (function
                | Ok q -> print_endline (describe_quote q)
                | Error e -> eprintf "Quote failed: %s\n" (Rest.Error.to_string e))) )

let command = Core.Command.group ~summary:"LCX Liberty DEX Commands" [quote_command]
