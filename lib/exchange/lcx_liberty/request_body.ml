open Core

module Sell = struct
  type t =
    | Base_units of string
    | Human of string
  [@@deriving sexp, compare, equal]

  let to_field = function
    | Base_units s -> ("amountIn", `String s)
    | Human s -> ("amount", `String s)
end

module Venue_filter = struct
  type t =
    | Exclude of string list
    | Include of string list
  [@@deriving sexp, compare, equal]

  let to_field t =
    let strings keys = `List (List.map keys ~f:(fun key -> `String key)) in
      match t with
      | Exclude keys -> ("excludeVenues", strings keys)
      | Include keys -> ("includeVenues", strings keys)
end

module Pull = struct
  type t =
    | Allowance
    | Permit2
  [@@deriving sexp, compare, equal]

  let to_string = function
    | Allowance -> "allowance"
    | Permit2 -> "permit2"
end

module Bundle = struct
  type sell =
    { token: string
    ; amount: Sell.t }
  [@@deriving sexp, compare, equal]

  type buy =
    { token: string
    ; bps: int }
  [@@deriving sexp, compare, equal]

  let sell_to_json (sell : sell) =
    `Assoc [("token", `String sell.token); Sell.to_field sell.amount]

  let buy_to_json (buy : buy) =
    `Assoc [("token", `String buy.token); ("bps", `Int buy.bps)]
end

type t = Yojson.Safe.t

let string s = `String s
let int i = `Int i
let bool b = `Bool b
let float f = `Float f
let opt key to_json value = Option.to_list value |> List.map ~f:(fun v -> (key, to_json v))
let opt_filter filter = Option.to_list filter |> List.map ~f:Venue_filter.to_field

(* Fields every priced request starts with. *)
let trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator =
  [ ("chainId", `Int chain_id)
  ; ("tokenIn", `String token_in)
  ; ("tokenOut", `String token_out)
  ; Sell.to_field sell ]
  @ opt "decimals" int decimals
  @ opt "slippageBps" int slippage_bps
  @ opt "integrator" string integrator

let execution ~taker ~deadline_secs =
  ("taker", `String taker) :: opt "deadlineSecs" int deadline_secs

let quote
  ~chain_id
  ~token_in
  ~token_out
  ~sell
  ?decimals
  ?slippage_bps
  ?integrator
  ?include_unexecutable
  ?venue_filter
  ()
  =
  `Assoc
    (trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator
     @ opt "includeUnexecutable" bool include_unexecutable
     @ opt_filter venue_filter)

let swap
  ~chain_id
  ~token_in
  ~token_out
  ~sell
  ~taker
  ?decimals
  ?slippage_bps
  ?deadline_secs
  ?integrator
  ?venue_filter
  ()
  =
  `Assoc
    (trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator
     @ opt_filter venue_filter
     @ execution ~taker ~deadline_secs)

let cross_chain_quote
  ~chain_id
  ~to_chain_id
  ~token_in
  ~token_out
  ~sell
  ~recipient
  ?decimals
  ?slippage_bps
  ?integrator
  ()
  =
  `Assoc
    (trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator
     @ [("toChainId", `Int to_chain_id); ("recipient", `String recipient)])

let build ~quote_id ~recipient ?slippage_bps ?deadline_secs () =
  `Assoc
    ([("quoteId", `String quote_id); ("recipient", `String recipient)]
     @ opt "slippageBps" int slippage_bps
     @ opt "deadlineSecs" int deadline_secs)

let permit ~chain_id ~token ~owner =
  `Assoc [("chainId", `Int chain_id); ("token", `String token); ("owner", `String owner)]

let prices ~chain_id ~tokens =
  `Assoc [("chainId", `Int chain_id); ("tokens", `List (List.map tokens ~f:string))]

let stablecoin
  ~chain_id
  ~token_in
  ~token_out
  ~sell
  ?taker
  ?decimals
  ?slippage_bps
  ?deadline_secs
  ?integrator
  ?max_par_deviation_bps
  ?allow_off_peg
  ()
  =
  `Assoc
    (trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator
     @ opt "maxParDeviationBps" float max_par_deviation_bps
     @ opt "allowOffPeg" bool allow_off_peg
     @ Option.value_map taker ~default:[] ~f:(fun taker -> execution ~taker ~deadline_secs))

let rwa
  ~chain_id
  ~token_in
  ~token_out
  ~sell
  ?taker
  ?decimals
  ?slippage_bps
  ?deadline_secs
  ?integrator
  ?max_ref_deviation_bps
  ?allow_off_reference
  ?allow_unreferenced
  ()
  =
  `Assoc
    (trade ~chain_id ~token_in ~token_out ~sell ~decimals ~slippage_bps ~integrator
     @ opt "maxRefDeviationBps" float max_ref_deviation_bps
     @ opt "allowOffReference" bool allow_off_reference
     @ opt "allowUnreferenced" bool allow_unreferenced
     @ Option.value_map taker ~default:[] ~f:(fun taker -> execution ~taker ~deadline_secs))

let buys_field buys = ("buys", `List (List.map buys ~f:Bundle.buy_to_json))

let multi_quote ~chain_id ~hub ~sells ~buys ?slippage_bps ?venue_filter () =
  `Assoc
    ([ ("chainId", `Int chain_id)
     ; ("hub", `String hub)
     ; ("sells", `List (List.map sells ~f:Bundle.sell_to_json)) ]
     @ (match buys with
        | [] -> []
        | _ :: _ -> [buys_field buys])
     @ opt "slippageBps" int slippage_bps
     @ opt_filter venue_filter)

let multi_build ~multi_quote_id ~recipient ~pull ?taker ?deadline_secs () =
  `Assoc
    ([ ("multiQuoteId", `String multi_quote_id)
     ; ("recipient", `String recipient)
     ; ("pull", `String (Pull.to_string pull)) ]
     @ opt "taker" string taker
     @ opt "deadlineSecs" int deadline_secs)

let multi_cross_quote
  ~from_chain_id
  ~to_chain_id
  ~corridor
  ~amount
  ~buys
  ~recipient
  ?slippage_bps
  ()
  =
  `Assoc
    ([ ("fromChainId", `Int from_chain_id)
     ; ("toChainId", `Int to_chain_id)
     ; ("corridor", `String corridor)
     ; ("amount", `String amount)
     ; buys_field buys
     ; ("recipient", `String recipient) ]
     @ opt "slippageBps" int slippage_bps)

let multi_cross_build ~multi_quote_id ~recipient ?source_quote_id () =
  `Assoc
    ([("multiQuoteId", `String multi_quote_id); ("recipient", `String recipient)]
     @ opt "sourceQuoteId" string source_quote_id)
