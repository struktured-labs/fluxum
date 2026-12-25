(** Request bodies of the POST endpoints, as pure functions.

    Options left out are omitted from the JSON, so LCX's own defaults apply. *)

(** How much to sell. LCX takes base units or a decimal string, never both. *)
module Sell : sig
  type t =
    | Base_units of string (** ["1000000"] is one USDC *)
    | Human of string (** ["1.5"], converted by LCX *)
  [@@deriving sexp, compare, equal]
end

(** Venues to route around, or the only ones to route through; LCX refuses both
    at once. Keys are those of [/v1/venues]. *)
module Venue_filter : sig
  type t =
    | Exclude of string list
    | Include of string list
  [@@deriving sexp, compare, equal]
end

(** How a bundle's router collects the tokens being sold. *)
module Pull : sig
  type t =
    | Allowance
    | Permit2 (** by a signature the caller's wallet makes *)
  [@@deriving sexp, compare, equal]
end

(** Legs of a bundle. *)
module Bundle : sig
  type sell =
    { token: string
    ; amount: Sell.t }
  [@@deriving sexp, compare, equal]

  type buy =
    { token: string
    ; bps: int (** share of the hub token; shares sum to 10000 *) }
  [@@deriving sexp, compare, equal]
end

type t = Yojson.Safe.t

val quote
  :  chain_id:int
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?integrator:string
  -> ?include_unexecutable:bool
  -> ?venue_filter:Venue_filter.t
  -> unit
  -> t

val swap
  :  chain_id:int
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> taker:string
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?deadline_secs:int
  -> ?integrator:string
  -> ?venue_filter:Venue_filter.t
  -> unit
  -> t

val cross_chain_quote
  :  chain_id:int
  -> to_chain_id:int
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> recipient:string
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?integrator:string
  -> unit
  -> t

val build
  :  quote_id:string
  -> recipient:string
  -> ?slippage_bps:int
  -> ?deadline_secs:int
  -> unit
  -> t

val permit : chain_id:int -> token:string -> owner:string -> t
val prices : chain_id:int -> tokens:string list -> t

(** A quote without [taker], a swap with it. [deadline_secs] only matters to a
    swap. *)
val stablecoin
  :  chain_id:int
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> ?taker:string
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?deadline_secs:int
  -> ?integrator:string
  -> ?max_par_deviation_bps:float
  -> ?allow_off_peg:bool
  -> unit
  -> t

(** As {!stablecoin}: a quote without [taker], a swap with it. *)
val rwa
  :  chain_id:int
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> ?taker:string
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?deadline_secs:int
  -> ?integrator:string
  -> ?max_ref_deviation_bps:float
  -> ?allow_off_reference:bool
  -> ?allow_unreferenced:bool
  -> unit
  -> t

val multi_quote
  :  chain_id:int
  -> hub:string
  -> sells:Bundle.sell list
  -> buys:Bundle.buy list
  -> ?slippage_bps:int
  -> ?venue_filter:Venue_filter.t
  -> unit
  -> t

val multi_build
  :  multi_quote_id:string
  -> recipient:string
  -> pull:Pull.t
  -> ?taker:string
  -> ?deadline_secs:int
  -> unit
  -> t

val multi_cross_quote
  :  from_chain_id:int
  -> to_chain_id:int
  -> corridor:string
  -> amount:string
  -> buys:Bundle.buy list
  -> recipient:string
  -> ?slippage_bps:int
  -> unit
  -> t

val multi_cross_build
  :  multi_quote_id:string
  -> recipient:string
  -> ?source_quote_id:string
  -> unit
  -> t
