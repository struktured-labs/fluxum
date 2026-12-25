(** Client for LCX's developer API.

    Every call takes the {!Cfg.S} whose chain, key and deadline apply, and
    returns a typed response or an {!Error.t}; none raises. Amounts are strings
    of base units, as on chain.

    Nothing here signs or broadcasts. {!swap}, {!build} and their counterparts
    return unsigned transactions. LCX's [POST /v1/submit], which broadcasts, is
    not bound. *)

open Core
open Async
module Error = Api_error
module Types = Api_types
module Body = Request_body
module Sell = Request_body.Sell
module Venue_filter = Request_body.Venue_filter
module Pull = Request_body.Pull
module Bundle = Request_body.Bundle

type 'a response = ('a, Error.t) Deferred.Result.t

(** Chains LCX has listed, with the symbol of the coin that pays gas. Ask
    {!val-chains} for what is being served now. *)
module Chains : sig
  type t =
    { key: string
    ; chain_id: int
    ; native_symbol: string }
  [@@deriving sexp, compare, equal]

  val all : t list

  (** Chain ID for a key such as ["base"], in any case. *)
  val of_key : string -> int option

  val native_symbol : int -> string option
end

(** Ethereum mainnet addresses, and the placeholder for a native coin. *)
module Tokens : sig
  (** The zero address: the chain's native coin, except on a chain whose
      [nativeIsToken] is set. *)
  val native : string

  val weth : string
  val usdc : string
  val usdt : string
  val wbtc : string
end

(** Lets a swap request be repeated without building a second one. *)
module Idempotency_key : sig
  type t

  (** 1 to 128 visible ASCII characters. *)
  val of_string : string -> (t, string) Result.t

  val to_string : t -> string
end

(** {2 Decoding} *)

(** Open LCX's envelope: the [data] of a success, or the typed failure. *)
val decode_response
  :  ?retry_after:Time_ns.Span.t
  -> status:int
  -> body:string
  -> unit
  -> (Yojson.Safe.t, [> Error.t]) Result.t

(** Apply a [Types] decoder; a mismatch names the field and quotes the start
    of the JSON. *)
val parse
  :  (Yojson.Safe.t -> ('a, string) Result.t)
  -> Yojson.Safe.t
  -> ('a, [> Error.json]) Result.t

(** {2 Service and account} *)

(** [GET /health]; needs no key. A body that decodes is [Ok] whatever the HTTP
    status: read [status]. *)
val health : (module Cfg.S) -> Types.health response

(** [GET /ready]; needs no key. A service that is not ready is an [Ok] whose
    [ready] is false. *)
val ready : (module Cfg.S) -> Types.readiness response

(** [GET /v1/chains] *)
val chains : (module Cfg.S) -> Types.chain list response

(** [GET /v1/venues] *)
val venues : (module Cfg.S) -> Types.venue list response

(** [GET /v1/usage] *)
val usage : (module Cfg.S) -> Types.usage response

(** [GET /v1/plans] *)
val plans : (module Cfg.S) -> Types.plan list response

(** [GET /v1/stats] *)
val stats : (module Cfg.S) -> Types.stats response

(** {2 Tokens and prices} *)

(** One page of [GET /v1/tokens], 60 rows by default and at most 200.
    [search] matches a symbol, a name or an address. *)
val tokens
  :  (module Cfg.S)
  -> ?search:string
  -> ?offset:int
  -> ?limit:int
  -> unit
  -> Types.tokens_page response

module Token_listing : sig
  type t =
    { tokens: Types.token list
    ; next_offset: int option
      (** where to resume when [max_tokens] cut the listing short; [None] when
          it is complete. Not the number of [tokens]: LCX's offsets also count
          rows it left out. *) }
end

(** 2,000 *)
val default_max_tokens : int

(** Follow the pages of {!tokens} up to [max_tokens] (default
    {!default_max_tokens}), within the free plan's rate limit. *)
val all_tokens
  :  (module Cfg.S)
  -> ?search:string
  -> ?max_tokens:int
  -> unit
  -> Token_listing.t response

(** [GET /v1/price] *)
val price : (module Cfg.S) -> token:string -> Types.price response

(** [POST /v1/prices] *)
val prices : (module Cfg.S) -> tokens:string list -> Types.price_batch response

(** [GET /v1/price/history]: the close on [day], in UTC. *)
val price_history
  :  (module Cfg.S)
  -> token:string
  -> day:Date.t
  -> Types.historic_price response

(** {2 Approvals} *)

(** [GET /v1/allowance]: whether [taker] must approve before swapping
    [amount] base units. *)
val allowance
  :  (module Cfg.S)
  -> token:string
  -> taker:string
  -> amount:string
  -> Types.allowance response

(** [POST /v1/permit]: EIP-2612 typed data for the owner's wallet to sign. *)
val permit : (module Cfg.S) -> token:string -> owner:string -> Types.typed_data response

(** {2 Quotes and unsigned swaps} *)

(** [POST /v1/quote]. [decimals] is for a token LCX does not index.
    [include_unexecutable] also returns a route whose impact is too high to
    build. *)
val quote
  :  (module Cfg.S)
  -> token_in:string
  -> token_out:string
  -> sell:Sell.t
  -> ?decimals:int
  -> ?slippage_bps:int
  -> ?integrator:string
  -> ?include_unexecutable:bool
  -> ?venue_filter:Venue_filter.t
  -> unit
  -> Types.quote response

(** [POST /v1/swap]: a quote plus the unsigned call that executes it. *)
val swap
  :  (module Cfg.S)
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
  -> Types.swap response

(** [POST /v1/build]: the unsigned call for an earlier {!val-quote}. *)
val build
  :  (module Cfg.S)
  -> quote_id:string
  -> recipient:string
  -> ?slippage_bps:int
  -> ?deadline_secs:int
  -> unit
  -> Types.transaction response

(** Two quotes that approximate a book: sell [amount] of the base, then sell
    the proceeds back. *)
val order_book
  :  (module Cfg.S)
  -> base_token:string
  -> quote_token:string
  -> amount:string
  -> (Types.quote * Types.quote) response

(** {2 Cross-chain} *)

(** Routes that end on another chain. The config's chain is the source. *)
module Cross_chain : sig
  (** [POST /v1/quote] with a destination chain. *)
  val quote
    :  (module Cfg.S)
    -> to_chain_id:int
    -> token_in:string
    -> token_out:string
    -> sell:Sell.t
    -> recipient:string
    -> ?decimals:int
    -> ?slippage_bps:int
    -> ?integrator:string
    -> unit
    -> Types.Cross_chain.quote_response response

  (** [POST /v1/build] for a cross-chain quote. *)
  val build
    :  (module Cfg.S)
    -> quote_id:string
    -> recipient:string
    -> ?slippage_bps:int
    -> ?deadline_secs:int
    -> unit
    -> Types.Cross_chain.build response

  (** [GET /v1/bridge/transfers] *)
  val transfers
    :  (module Cfg.S)
    -> wallet:string
    -> ?limit:int
    -> ?cursor:string
    -> unit
    -> Types.Bridge.transfers_page response

  (** [GET /v1/bridge/transfers/{id}] *)
  val transfer : (module Cfg.S) -> id:string -> Types.Bridge.transfer response

  (** [GET /v1/bridge/health] *)
  val health : (module Cfg.S) -> Types.Bridge.health response
end

(** {2 Bundles} *)

(** Several sells into one hub token and several buys out of it, in one
    transaction. *)
module Multi : sig
  (** [POST /v1/multi/quote] *)
  val quote
    :  (module Cfg.S)
    -> hub:string
    -> sells:Bundle.sell list
    -> ?buys:Bundle.buy list
    -> ?slippage_bps:int
    -> ?venue_filter:Venue_filter.t
    -> unit
    -> Types.Multi.quote response

  (** [POST /v1/multi/build] *)
  val build
    :  (module Cfg.S)
    -> multi_quote_id:string
    -> recipient:string
    -> pull:Pull.t
    -> ?taker:string
    -> ?deadline_secs:int
    -> unit
    -> Types.Multi.build response

  (** [GET /v1/multi/xcorridors], from the config's chain. *)
  val corridors : (module Cfg.S) -> to_chain_id:int -> Types.Multi.corridors response

  (** [POST /v1/multi/xquote]: bridge [amount] base units and buy on the other
      side. [corridor] is the source-chain address, [from], of one of
      {!corridors}. *)
  val cross_quote
    :  (module Cfg.S)
    -> to_chain_id:int
    -> corridor:string
    -> amount:string
    -> buys:Bundle.buy list
    -> recipient:string
    -> ?slippage_bps:int
    -> unit
    -> Types.Multi.cross_quote response

  (** [POST /v1/multi/xbuild]. [source_quote_id] is a same-chain bundle to run
      before the bridge, in the same transaction. *)
  val cross_build
    :  (module Cfg.S)
    -> multi_quote_id:string
    -> recipient:string
    -> ?source_quote_id:string
    -> unit
    -> Types.Multi.cross_build response
end

(** {2 Stablecoins and real-world assets} *)

(** Swaps refused when the price is too far from par. *)
module Stablecoins : sig
  (** [GET /v1/stablecoins/coins], on every chain unless [chain_id] is given. *)
  val coins : (module Cfg.S) -> ?chain_id:int -> unit -> Types.Stablecoin.coins response

  (** [POST /v1/stablecoins/quote] *)
  val quote
    :  (module Cfg.S)
    -> token_in:string
    -> token_out:string
    -> sell:Sell.t
    -> ?decimals:int
    -> ?slippage_bps:int
    -> ?integrator:string
    -> ?max_par_deviation_bps:float
    -> ?allow_off_peg:bool
    -> unit
    -> Types.Stablecoin.quote_response response

  (** [POST /v1/stablecoins/swap] *)
  val swap
    :  (module Cfg.S)
    -> token_in:string
    -> token_out:string
    -> sell:Sell.t
    -> taker:string
    -> ?decimals:int
    -> ?slippage_bps:int
    -> ?deadline_secs:int
    -> ?integrator:string
    -> ?max_par_deviation_bps:float
    -> ?allow_off_peg:bool
    -> ?idempotency_key:Idempotency_key.t
    -> unit
    -> Types.Stablecoin.swap_response response
end

(** Swaps of tokenized assets, refused when the price is too far from what the
    token stands for. *)
module Rwa : sig
  (** [GET /v1/rwa/assets], on every chain unless [chain_id] is given. *)
  val assets
    :  (module Cfg.S)
    -> ?chain_id:int
    -> ?category:string
    -> unit
    -> Types.Rwa.assets response

  (** [POST /v1/rwa/quote] *)
  val quote
    :  (module Cfg.S)
    -> token_in:string
    -> token_out:string
    -> sell:Sell.t
    -> ?decimals:int
    -> ?slippage_bps:int
    -> ?integrator:string
    -> ?max_ref_deviation_bps:float
    -> ?allow_off_reference:bool
    -> ?allow_unreferenced:bool
    -> unit
    -> Types.Rwa.quote_response response

  (** [POST /v1/rwa/swap] *)
  val swap
    :  (module Cfg.S)
    -> token_in:string
    -> token_out:string
    -> sell:Sell.t
    -> taker:string
    -> ?decimals:int
    -> ?slippage_bps:int
    -> ?deadline_secs:int
    -> ?integrator:string
    -> ?max_ref_deviation_bps:float
    -> ?allow_off_reference:bool
    -> ?allow_unreferenced:bool
    -> ?idempotency_key:Idempotency_key.t
    -> unit
    -> Types.Rwa.swap_response response
end

(** {2 Swap history} *)

module Swap_history : sig
  (** [GET /v1/swaps], newest first, on every chain unless [chain_id] is given.
      Read [coverage] before taking an empty page to mean no swaps. *)
  val page
    :  (module Cfg.S)
    -> address:string
    -> ?chain_id:int
    -> ?limit:int
    -> ?cursor:string
    -> unit
    -> Types.Swap_history.page response

  (** [GET /v1/swaps/health] *)
  val health : (module Cfg.S) -> Types.Swap_history.health response
end
