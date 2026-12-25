(** LCX Liberty wire types, one per documented response, plus pure views of
    them. Fields keep their wire names.

    Decoders ignore fields they do not know, so an addition on LCX's side is
    not a failure. A field is optional here when LCX documents it as nullable,
    or when a live response has been seen without it. *)

open Core

(* ============================================================ *)
(* Building blocks *)
(* ============================================================ *)

(** JSON passed through untouched, for payloads a wallet must see verbatim. *)
module Json = struct
  type t = Yojson.Safe.t

  let equal = Yojson.Safe.equal
  let to_yojson = Fn.id
  let of_yojson json = Ok json
  let sexp_of_t json = Sexp.Atom (Yojson.Safe.to_string json)
end

(** A JSON object used as a dictionary, such as prices keyed by address. Keys
    are unique and keep LCX's order. An association list rather than a [Map]:
    the generated encoders compare defaults with polymorphic equality, which
    raises on the closures inside a [Map]. *)
module Keyed : sig
  type 'a t = private (string * 'a) list [@@deriving sexp_of]

  val empty : 'a t
  val find : 'a t -> string -> 'a option
  val to_alist : 'a t -> (string * 'a) list
  val to_yojson : ('a -> Yojson.Safe.t) -> 'a t -> Yojson.Safe.t

  val of_yojson
    :  (Yojson.Safe.t -> ('a, string) Result.t)
    -> Yojson.Safe.t
    -> ('a t, string) Result.t
end = struct
  type 'a t = (string * 'a) list [@@deriving sexp_of]

  let empty = []
  let find t key = List.Assoc.find t key ~equal:String.equal
  let to_alist = Fn.id

  let to_yojson value_to_yojson t =
    `Assoc (List.map t ~f:(fun (key, value) -> (key, value_to_yojson value)))

  let of_yojson value_of_yojson = function
    | `Assoc fields ->
      (match List.find_a_dup fields ~compare:(Comparable.lift String.compare ~f:fst) with
       | Some (key, _) -> Error (sprintf "duplicate key %S" key)
       | None ->
         let open Result.Let_syntax in
           List.map fields ~f:(fun (key, json) ->
             let%map value = value_of_yojson json in
               (key, value))
           |> Result.all)
    | _ -> Error "expected an object"
end

module type Wire_name = sig
  type t

  val of_wire : string -> t
  val to_wire : t -> string
end

(** JSON converters for a variant spelled as a string. LCX adds values over
    time, so each such variant keeps an [Other] case. *)
module Wire_json (M : Wire_name) = struct
  let to_yojson t = `String (M.to_wire t)

  let of_yojson = function
    | `String s -> Ok (M.of_wire s)
    | _ -> Error "expected a string"
end

(* ============================================================ *)
(* Quotes *)
(* ============================================================ *)

(** Sell side of a quote. [decimals] is [None] for a token the index has none for. *)
type input =
  { token: string
  ; amount: string (** base units *)
  ; decimals: int option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** Buy side of a quote. [minimumAmount] is the on-chain floor implied by
    [slippageBps]; the router reverts below it. *)
type output =
  { token: string
  ; amount: string (** base units, after fee *)
  ; minimumAmount: string (** base units *)
  ; decimals: int option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** One pool hop. Uniswap v4 pools live inside one singleton contract and have
    no address of their own: LCX sends [pool = null] and a [poolId]. See
    {!hop_pool}. *)
type hop =
  { pool: string option [@default None] (** pool contract address *)
  ; poolId: string option [@default None] (** 32-byte Uniswap v4 pool ID *)
  ; dex: string [@default ""] (** venue key, as [/v1/venues] lists it *)
  ; family: string [@default ""]
  ; conditional: bool [@default false]
  ; tokenIn: string [@default ""]
  ; tokenOut: string [@default ""]
  ; tokenInSymbol: string option [@default None]
  ; tokenOutSymbol: string option [@default None]
  ; tokenInDecimals: int option [@default None]
  ; tokenOutDecimals: int option [@default None]
  ; tokenInLogo: string option [@default None]
  ; tokenOutLogo: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** One leg of the split: its share of the input, its output and its path. *)
type route =
  { amountIn: string
  ; amountOut: string
  ; hops: hop list [@default []] }
[@@deriving yojson {strict= false}, sexp_of]

(** Integrator fee the quote was priced with. [bps] is 0 with no integrator. *)
type fee =
  { amount: string [@default "0"]
  ; bps: int [@default 0]
  ; grossAmount: string option [@default None]
  ; integrator: string option [@default None]
  ; integratorSource: string option [@default None]
  ; token: string option [@default None]
  ; usd: float option [@default None]
  ; status: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** The venue filter a quote was routed under, echoed back. *)
type applied_venue_filter =
  { mode: string (** ["include"] or ["exclude"] *)
  ; venues: string list
  ; notOnChain: string list [@default []] (** filter keys with no venue on this chain *) }
[@@deriving yojson {strict= false}, sexp_of]

(** A priced same-chain route. Quotes expire 120 seconds after [createdAt]. *)
type quote =
  { quoteId: string (** pass to [/v1/build] *)
  ; chainId: int
  ; input: input
  ; output: output
  ; priceImpactPct: float option [@default None]
    (** Percent of input value lost. [None]: a side can't be priced; warn. *)
  ; gasEstimateWei: string option [@default None]
  ; gasFeeUSD: float option [@default None]
  ; blockNumber: int (** chain state the price was computed against *)
  ; createdAt: int (** Unix seconds *)
  ; expiresAt: int (** Unix seconds *)
  ; slippageBps: int [@default 50]
  ; routes: route list [@default []]
  ; venues: string list [@default []]
  ; venueFilter: applied_venue_filter option [@default None]
  ; spender: string option [@default None] (** router contract to approve *)
  ; stale: bool [@default false] (** index was behind the chain head *)
  ; fee: fee option [@default None]
  ; nativeIn: bool [@default false]
  ; nativeOut: bool [@default false]
  ; otcRecommended: bool [@default false]
  ; usdValueIn: float option [@default None]
  ; usdValueOut: float option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [POST /v1/quote]. *)
type quote_response =
  { quote: quote
  ; permitData: Json.t option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Unsigned transactions *)
(* ============================================================ *)

(** An unsigned call, in the shape a wallet's [sendTransaction] takes. This
    library only returns it: nothing here signs or broadcasts. *)
type call =
  { to_: string [@key "to"]
  ; data: string
  ; value: string (** wei; non-zero only when the native coin is sold *)
  ; chainId: int option [@default None]
  ; gas: string option [@default None]
  ; from: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** LCX's dry run of the transaction. *)
type simulation =
  { status: string
  ; why: string option [@default None]
  ; quoted: string option [@default None]
  ; delivered: string option [@default None]
  ; deliveredVsQuotedBps: float option [@default None]
  ; funded: bool option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** A built swap. [call] is [None] on a chain with no router deployed: there
    is then nothing to send. *)
type transaction =
  { call: call option [@key "swap"] [@default None]
  ; amountOut: string option [@default None]
  ; minAmountOut: string option [@default None] (** floor written into the calldata *)
  ; deadline: string option [@default None] (** Unix seconds *)
  ; routerDeployed: bool [@default true]
  ; simulation: simulation option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** [/v1/build] nests the call under [swap]. The [/v1/swap] family documents
    [to], [data] and [value] at the top level, so those are read when there is
    no [swap] object. *)
let transaction_of_yojson json =
  let nested =
    match json with
    | `Assoc fields ->
      let field name = List.Assoc.find fields name ~equal:String.equal in
        (match field "swap", field "to" with
         | (None | Some `Null), Some (`String _) ->
           `Assoc (("swap", json) :: List.Assoc.remove fields "swap" ~equal:String.equal)
         | _, _ -> json)
    | _ -> json
  in
    Result.map (transaction_of_yojson nested) ~f:(fun t ->
      match t.routerDeployed with
      | true -> t
      | false -> {t with call= None})

(** [data] of [POST /v1/swap]: the quote plus its calldata. *)
type swap =
  { quote: quote
  ; transaction: transaction
  ; permitData: Json.t option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Approvals *)
(* ============================================================ *)

(** [data] of [GET /v1/allowance]. *)
type allowance =
  { token: string
  ; taker: string option [@default None]
  ; amount: string option [@default None]
  ; spender: string option [@default None] (** exactly what to approve *)
  ; allowance: string option [@default None]
    (** base units; [None] when approval does not apply *)
  ; required: bool (** an approval is needed before swapping [amount] *)
  ; permit2: string option [@default None]
  ; reason: string option [@default None] (** why approval does not apply *) }
[@@deriving yojson {strict= false}, sexp_of]

(** EIP-712 typed data for the caller's wallet to sign. [types], [domain] and
    [message] are kept verbatim: any change would alter the signed hash. *)
type typed_data =
  { types: Json.t
  ; primaryType: string
  ; domain: Json.t
  ; message: Json.t
  ; token: string option [@default None] (** set on a bundle's EIP-2612 permits *)
  ; note: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Cross-chain *)
(* ============================================================ *)

module Cross_chain = struct
  (** What happens, in order, between the two chains. *)
  module Shape = struct
    module T = struct
      type t =
        | Direct
        | Swap_bridge
        | Bridge_swap
        | Swap_bridge_swap
        | Other of string
      [@@deriving sexp_of, compare, equal]

      let of_wire = function
        | "DIRECT" -> Direct
        | "SWAP_BRIDGE" -> Swap_bridge
        | "BRIDGE_SWAP" -> Bridge_swap
        | "SWAP_BRIDGE_SWAP" -> Swap_bridge_swap
        | other -> Other other

      let to_wire = function
        | Direct -> "DIRECT"
        | Swap_bridge -> "SWAP_BRIDGE"
        | Bridge_swap -> "BRIDGE_SWAP"
        | Swap_bridge_swap -> "SWAP_BRIDGE_SWAP"
        | Other other -> other
    end

    include T
    include Wire_json (T)
  end

  (** Who stands behind the funds while they are between chains. *)
  module Trust_tier = struct
    module T = struct
      type t =
        | Issuer (** the token's issuer mints on the far side (CCTP) *)
        | Canonical (** the rollup's own bridge *)
        | Relayer_backed (** a relayer fronts the funds (Across) *)
        | Other of string
      [@@deriving sexp_of, compare, equal]

      let of_wire = function
        | "issuer" -> Issuer
        | "canonical" -> Canonical
        | "relayer_backed" -> Relayer_backed
        | other -> Other other

      let to_wire = function
        | Issuer -> "issuer"
        | Canonical -> "canonical"
        | Relayer_backed -> "relayer_backed"
        | Other other -> other
    end

    include T
    include Wire_json (T)
  end

  type bridge_fee =
    { name: string
    ; amount: string (** base units of [token] *)
    ; token: string
    ; amountUsd: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type bridge_leg =
    { adapter: string (** ["across"], ["cctp"], ... *)
    ; corridor: string (** asset that crosses, such as ["USDC"] *)
    ; fromChainId: int
    ; toChainId: int
    ; tokenIn: string
    ; tokenOut: string
    ; amountIn: string
    ; out: string
    ; minOut: string
    ; etaSec: float option [@default None]
    ; trustTier: Trust_tier.t
    ; fees: bridge_fee list [@default []]
    ; maxAmount: string option [@default None]
    ; approvalTarget: string option [@default None]
    ; gasFeeUSD: float option [@default None]
    ; expiresAt: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type leg_route =
    { routes: route list [@default []]
    ; venues: string list [@default []]
    ; stale: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  type swap_leg =
    { chainId: int
    ; tokenIn: string
    ; tokenOut: string
    ; amountIn: string
    ; out: string
    ; minOut: string
    ; slippageBps: int option [@default None]
    ; gasEstimateWei: string option [@default None]
    ; gasFeeUSD: float option [@default None]
    ; spender: string option [@default None]
    ; etaSec: float option [@default None]
    ; expiresAt: int option [@default None]
    ; route: leg_route option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type leg =
    | Bridge of bridge_leg
    | Swap of swap_leg
  [@@deriving sexp_of]

  let leg_to_yojson leg =
    let tag kind = function
      | `Assoc fields -> `Assoc (("kind", `String kind) :: fields)
      | json -> json
    in
      match leg with
      | Bridge leg -> tag "bridge" (bridge_leg_to_yojson leg)
      | Swap leg -> tag "swap" (swap_leg_to_yojson leg)

  let leg_of_yojson = function
    | `Assoc fields as json ->
      (match List.Assoc.find fields "kind" ~equal:String.equal with
       | Some (`String "bridge") ->
         Result.map (bridge_leg_of_yojson json) ~f:(fun leg -> Bridge leg)
       | Some (`String "swap") ->
         Result.map (swap_leg_of_yojson json) ~f:(fun leg -> Swap leg)
       | Some (`String kind) -> Error (sprintf "unknown leg kind %S" kind)
       | Some _ | None -> Error "leg without a kind")
    | _ -> Error "expected a leg object"

  type approval =
    { target: string
    ; amount: string (** the exact input the deposit pulls *)
    ; token: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** A route that ends on another chain. Not atomic: the source transaction
      can confirm minutes before delivery. Read [endToEndMinOut], not the last
      leg's [minOut]. Expires about 25 seconds after [createdAt]. *)
  type quote =
    { quoteId: string
    ; shape: Shape.t
    ; fromChainId: int
    ; toChainId: int
    ; tokenIn: string
    ; tokenOut: string
    ; amountIn: string
    ; recipient: string
    ; slippageBps: int [@default 50]
    ; legs: leg list
    ; endToEndOut: string
    ; endToEndMinOut: string
    ; etaSec: float option [@default None]
    ; trustTier: Trust_tier.t
    ; approval: approval option [@default None]
      (** [None] for a native input. A build can name another target: approve
          the build's, not this one. *)
    ; gasFeeUSD: float option [@default None]
    ; createdAt: int
    ; expiresAt: int
    ; netOut: string option [@default None] (** ranking key: floor less known gas *)
    ; gasAccounted: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** A corridor and bridge that were considered and refused, and why. *)
  type rejected =
    { shape: Shape.t
    ; corridor: string
    ; adapter: string option [@default None]
    ; stage: string
    ; reason: string }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/quote] with [toChainId]. *)
  type quote_response =
    { quote: quote (** best by net output *)
    ; alternatives: quote list [@default []] (** the rest, best first *)
    ; rejected: rejected list [@default []] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/build] for a cross-chain [quoteId]: one unsigned call
      on the source chain. Follow delivery with [transferId]. *)
  type build =
    { quoteId: string
    ; shape: Shape.t
    ; adapter: string
    ; fromChainId: int
    ; toChainId: int
    ; recipient: string
    ; approval: approval option [@default None]
    ; transactionRequest: call
    ; transferId: string
    ; refundVault: string option [@default None]
    ; endToEndOut: string option [@default None]
    ; endToEndMinOut: string
    ; etaSec: float option [@default None]
    ; expiresAt: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]
end

(* ============================================================ *)
(* Tokens, chains and venues *)
(* ============================================================ *)

(** One indexed token. Symbols are not unique: identify a token by [address]. *)
type token =
  { address: string
  ; symbol: string option [@default None]
  ; name: string option [@default None]
  ; decimals: int option [@default None]
  ; chainId: int option [@default None]
  ; chain: string option [@default None]
  ; logo: string option [@default None]
  ; logoSource: string option [@default None]
  ; listed: bool option [@default None]
    (** LCX vouches the contract is the token its symbol claims *)
  ; cgListed: bool option [@default None]
  ; verified: bool option [@default None] (** a routing hub or the native coin *)
  ; thinLiquidity: bool option [@default None]
  ; thinLiquidityNote: string option [@default None]
  ; tier: string option [@default None]
  ; poolCount: int option [@default None]
  ; depthUsd: float option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/tokens]. Follow {!next_offset}, not the row count: a
    page can be short without being the last. *)
type tokens_page =
  { tokens: token list
  ; offset: int [@default 0]
  ; limit: int option [@default None]
  ; hasMore: bool [@default false]
  ; nextOffset: int option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

type default_pair =
  { from: token
  ; to_: token [@key "to"] }
[@@deriving yojson {strict= false}, sexp_of]

type chain =
  { chainId: int
  ; key: string
  ; name: string
  ; nativeSymbol: string [@default ""]
  ; wrappedNative: string option [@default None]
  ; nativeIsToken: bool [@default false]
    (** the gas coin is itself a token: send its address, not the zero address *)
  ; router: string option [@default None]
  ; routerDeployed: bool option [@default None] (** swaps can be built here *)
  ; available: bool [@default true] (** quoting is on *)
  ; unavailableReason: string option [@default None]
  ; ready: bool option [@default None] (** quotes are live and builds go through *)
  ; degraded: bool option [@default None] (** quotes work, builds are refused for now *)
  ; ageSeconds: float option [@default None]
  ; freshnessLimitSeconds: float option [@default None]
  ; ingesting: bool option [@default None]
  ; ingestAgeSeconds: float option [@default None]
  ; defaultPair: default_pair option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/chains]. *)
type chains_response = {chains: chain list} [@@deriving yojson {strict= false}, sexp_of]

(** [key] is what a venue filter takes and what [hop.dex] carries. *)
type venue =
  { key: string
  ; name: string }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/venues]. *)
type venues_response =
  { chainId: int
  ; venues: venue list }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Prices *)
(* ============================================================ *)

(** [data] of [GET /v1/price]. *)
type price =
  { usd: float option [@default None] (** [None]: nobody can price it; not zero *)
  ; change24h: float option [@default None] (** a ratio: 0.023 is +2.3% *)
  ; source: string option [@default None] (** ["index"] or ["external"] *)
  ; asOfBlock: int option [@default None]
  ; ageSeconds: float option [@default None]
  ; fetchedAt: int option [@default None]
  ; stale: bool [@default false]
  ; reason: string option [@default None] (** why there is no price *) }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [POST /v1/prices], keyed by token address. A token nobody can
    price is absent. *)
type price_batch =
  { prices: float Keyed.t
  ; sources: string Keyed.t [@default Keyed.empty]
  ; change24h: float option Keyed.t [@default Keyed.empty]
  ; fetchedAt: int Keyed.t [@default Keyed.empty]
  ; asOfBlocks: int Keyed.t [@default Keyed.empty]
  ; ageSeconds: float Keyed.t [@default Keyed.empty]
  ; stale: bool [@default false]
  ; staleByToken: bool Keyed.t [@default Keyed.empty] }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/price/history]: one token's close on one past day. *)
type historic_price =
  { chainId: int
  ; day: string (** yyyy-mm-dd *)
  ; token: string
  ; usd: float option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Account and service status *)
(* ============================================================ *)

type rate_limit =
  { perSecond: int
  ; perMinute: int }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/usage]. The counts are [None] on a plan with no cap. *)
type usage =
  { plan: string
  ; planLabel: string
  ; rateLimit: rate_limit
  ; monthlyCalls: int option [@default None]
  ; callsUsed: int option [@default None]
  ; callsRemaining: int option [@default None]
  ; overagePolicy: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

type plan =
  { code: string
  ; label: string
  ; rps: int
  ; rpm: int
  ; monthlyCalls: int option [@default None]
  ; maxApps: int option [@default None]
  ; retentionDays: int option [@default None]
  ; usdMonthly: float option [@default None]
  ; usdAnnualPerMonth: float option [@default None]
  ; custom: bool [@default false] }
[@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/plans]. *)
type plans_response = {plans: plan list} [@@deriving yojson {strict= false}, sexp_of]

(** [data] of [GET /v1/stats]: how much the index covers. *)
type stats =
  { chains: int
  ; pools: int
  ; tokens: int
  ; venues: int
  ; swapFeeBps: int [@default 0] }
[@@deriving yojson {strict= false}, sexp_of]

(** [GET /health]. LCX does not document the body beyond [status], so the
    whole of it is kept in [details]. *)
type health =
  { status: string
  ; details: Json.t }
[@@deriving sexp_of]

let health_to_yojson t = t.details

let health_of_yojson = function
  | `Assoc fields as details ->
    (match List.Assoc.find fields "status" ~equal:String.equal with
     | Some (`String status) -> Ok {status; details}
     | Some _ | None -> Error "health without a status")
  | _ -> Error "expected a health object"

type chain_readiness =
  { ready: bool
  ; bootstrapped: bool [@default false]
  ; lastBlock: int option [@default None]
  ; poolCount: int option [@default None]
  ; ageMs: int option [@default None]
  ; ingestAgeMs: int option [@default None]
  ; gasPriceWei: string option [@default None] }
[@@deriving yojson {strict= false}, sexp_of]

(** [GET /ready], keyed by chain ID. *)
type readiness =
  { ready: bool
  ; chains: chain_readiness Keyed.t [@default Keyed.empty] }
[@@deriving yojson {strict= false}, sexp_of]

(* ============================================================ *)
(* Stablecoins and real-world assets *)
(* ============================================================ *)

type daily_rate =
  { day: string
  ; usd: float }
[@@deriving yojson {strict= false}, sexp_of]

(** An independent USD price a token or currency is measured against. *)
type reference =
  { usd: float
  ; source: string
  ; updatedAt: int (** Unix seconds *)
  ; daily: daily_rate list [@default []] }
[@@deriving yojson {strict= false}, sexp_of]

module Stablecoin = struct
  type coin =
    { address: string
    ; symbol: string option [@default None]
    ; decimals: int option [@default None]
    ; currency: string (** ["USD"], ["EUR"] or ["CHF"] *) }
  [@@deriving yojson {strict= false}, sexp_of]

  type chain =
    { chainId: int
    ; chain: string
    ; named: bool [@default false]
    ; coins: coin list }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/stablecoins/coins]. [references] is keyed by
      non-dollar currency. *)
  type coins =
    { chains: chain list
    ; references: reference Keyed.t [@default Keyed.empty] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** How the quote compares with par, or with a reference rate across
      currencies. *)
  type verdict =
    { anchor: string
    ; currencyIn: string
    ; currencyOut: string
    ; parDeviationBps: float (** positive pays more than the anchor *)
    ; maxParDeviationBps: float
    ; minOut: string
      (** least the swap may deliver; read this, not the quote's minimum *)
    ; floorOut: string option [@default None]
    ; slippageBps: int
    ; offPegChecked: bool [@default true]
    ; named: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/stablecoins/quote]. *)
  type quote_response =
    { quote: quote
    ; stablecoin: verdict }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/stablecoins/swap]. *)
  type swap_response =
    { quote: quote
    ; stablecoin: verdict
    ; transaction: transaction }
  [@@deriving yojson {strict= false}, sexp_of]
end

(** Real-world assets: tokenized stocks, ETFs, metals and treasuries. *)
module Rwa = struct
  type asset =
    { address: string
    ; symbol: string
    ; name: string option [@default None]
    ; decimals: int option [@default None]
    ; issuer: string option [@default None]
    ; category: string option [@default None]
    ; underlying: string option [@default None] (** ["TSLA"], ["XAU"], ... *)
    ; reference: reference option [@default None]
    ; referenced: bool [@default false] (** it has a reference source at all *)
    ; marketHours: string option [@default None]
    ; depthUsd: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type chain =
    { chainId: int
    ; chain: string
    ; named: bool [@default false]
    ; assets: asset list }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/rwa/assets]. *)
  type assets =
    { usEquitiesOpen: bool
    ; chains: chain list }
  [@@deriving yojson {strict= false}, sexp_of]

  type quoted_asset =
    { symbol: string
    ; name: string option [@default None]
    ; issuer: string option [@default None]
    ; category: string option [@default None]
    ; underlying: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** How the quote compares with what the token stands for. *)
  type verdict =
    { asset: quoted_asset
    ; referenceIn: reference option [@default None]
    ; referenceOut: reference option [@default None]
    ; marketOpen: bool option [@default None]
    ; refDeviationBps: float option [@default None]
      (** positive pays more than the reference; [None] when unreferenced *)
    ; maxRefDeviationBps: float option [@default None]
    ; minOut: string
      (** least the swap may deliver; read this, not the quote's minimum *)
    ; floorOut: string option [@default None]
    ; slippageBps: int
    ; named: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/rwa/quote]. *)
  type quote_response =
    { quote: quote
    ; rwa: verdict }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/rwa/swap]. *)
  type swap_response =
    { quote: quote
    ; rwa: verdict
    ; transaction: transaction }
  [@@deriving yojson {strict= false}, sexp_of]
end

(* ============================================================ *)
(* Bundles: several tokens in, several out *)
(* ============================================================ *)

module Multi = struct
  type leg_error =
    { code: string
    ; message: string }
  [@@deriving yojson {strict= false}, sexp_of]

  (** One leg. A leg that could not be routed carries [error] while the others
      still price, so check it before building. *)
  type leg =
    { token: string
    ; bps: int option [@default None] (** buys only: share of the hub *)
    ; amountIn: string
    ; amountOut: string option [@default None]
    ; minimumAmount: string option [@default None]
    ; quoteId: string option [@default None]
    ; passthrough: bool [@default false] (** the leg already is the hub token *)
    ; usdValueIn: float option [@default None]
    ; usdValueOut: float option [@default None]
    ; gasFeeUSD: float option [@default None]
    ; priceImpact: float option [@default None]
    ; routes: route list [@default []]
    ; error: leg_error option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type totals =
    { usdIn: float option [@default None]
    ; usdOut: float option [@default None]
    ; gasFeeUSD: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/multi/quote]. *)
  type quote =
    { multiQuoteId: string
    ; chainId: int
    ; hub: string
    ; hubIsNative: bool [@default false]
    ; mode: string
    ; sells: leg list
    ; buys: leg list [@default []]
    ; hubExpected: string
    ; hubFloor: string (** what the sells guarantee; the buys are sized from it *)
    ; totals: totals
    ; spender: string
    ; venueFilter: applied_venue_filter option [@default None]
    ; createdAt: int
    ; expiresAt: int }
  [@@deriving yojson {strict= false}, sexp_of]

  (** What a sell token still needs before the bundle can be sent. *)
  module Token_status = struct
    module T = struct
      type t =
        | Ready
        | Signature
        | Permit
        | Approval
        | Other of string
      [@@deriving sexp_of, compare, equal]

      let of_wire = function
        | "ready" -> Ready
        | "signature" -> Signature
        | "permit" -> Permit
        | "approval" -> Approval
        | other -> Other other

      let to_wire = function
        | Ready -> "ready"
        | Signature -> "signature"
        | Permit -> "permit"
        | Approval -> "approval"
        | Other other -> other
    end

    include T
    include Wire_json (T)
  end

  type token_state =
    { token: string
    ; state: Token_status.t
    ; approveTarget: string option [@default None]
    ; needed: string }
  [@@deriving yojson {strict= false}, sexp_of]

  (** A sell dropped while building, and the check that dropped it. *)
  type skipped =
    { token: string
    ; code: string
    ; message: string }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/multi/build]. On the Permit2 path the calldata has
      an empty signature: once [permit2] is signed, re-encode it from [args]. *)
  type build =
    { multiQuoteId: string
    ; router: string
    ; entry: string (** router function the calldata calls *)
    ; mode: string
    ; transactionRequest: call
    ; args: Json.t
    ; permit2: typed_data option [@default None]
    ; permits2612: typed_data list [@default []]
    ; tokens: token_state list [@default []]
    ; skipped: skipped list [@default []]
    ; hubExpected: string
    ; hubFloor: string
    ; simulation: simulation option [@default None]
    ; deadline: string
    ; expiresAt: int }
  [@@deriving yojson {strict= false}, sexp_of]

  (** An asset a bundle can cross between two chains as. *)
  type corridor =
    { asset: string
    ; from: string
    ; to_: string [@key "to"]
    ; fromDecimals: int option [@default None]
    ; toDecimals: int option [@default None]
    ; fromIsWrappedNative: bool [@default false]
    ; toIsWrappedNative: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/multi/xcorridors], best corridor first. None means
      nothing can cross between the two chains. *)
  type corridors =
    { fromChainId: int
    ; toChainId: int
    ; corridors: corridor list
    ; oneTransaction: bool [@default false]
      (** the source router can swap and bridge in one transaction *) }
  [@@deriving yojson {strict= false}, sexp_of]

  type corridor_ends =
    { from: string
    ; to_: string [@key "to"] }
  [@@deriving yojson {strict= false}, sexp_of]

  type bridge =
    { adapter: string
    ; etaSecs: float option [@default None]
    ; minimumAmount: string }
  [@@deriving yojson {strict= false}, sexp_of]

  type cross_output =
    { token: string
    ; bps: int
    ; hubIn: string option [@default None]
    ; amount: string option [@default None]
    ; minimumAmount: string option [@default None]
    ; usdValueOut: float option [@default None]
    ; priceImpactPct: float option [@default None]
    ; passthrough: bool [@default false] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/multi/xquote]: the far side of a cross-chain bundle. *)
  type cross_quote =
    { multiQuoteId: string
    ; fromChainId: int
    ; toChainId: int
    ; corridor: corridor_ends
    ; amount: string
    ; delivered: string
    ; bridge: bridge
    ; outputs: cross_output list
    ; expiresAt: int }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [POST /v1/multi/xbuild]: the bridge deposit, or the bundle and
      the deposit as one call. *)
  type cross_build =
    { multiQuoteId: string
    ; router: string
    ; handler: string option [@default None]
    ; transactionRequest: call
    ; approval: Cross_chain.approval option [@default None]
    ; delivered: string option [@default None]
    ; dstPayloadHash: string option [@default None]
    ; outputs: cross_output list [@default []]
    ; dstDryRun: simulation option [@default None]
      (** LCX's dry run of the swaps on the destination chain *)
    ; etaSecs: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]
end

(* ============================================================ *)
(* History *)
(* ============================================================ *)

module Bridge = struct
  (** Where a transfer is. [Dst_fallback] is a success: the bridged asset
      arrived, unswapped, because the destination swap could not run. *)
  module State = struct
    module T = struct
      type t =
        | Quoted
        | Expired (** built, but never sent in time *)
        | Submitted
        | Src_confirmed
        | Bridge_pending
        | Bridge_complete
        | Dst_executed
        | Dst_fallback
        | Done
        | Refund_pending
        | Refunded
        | Awaiting_action
        | Needs_attention
        | Other of string
      [@@deriving sexp_of, compare, equal]

      let of_wire = function
        | "QUOTED" -> Quoted
        | "EXPIRED" -> Expired
        | "SUBMITTED" -> Submitted
        | "SRC_CONFIRMED" -> Src_confirmed
        | "BRIDGE_PENDING" -> Bridge_pending
        | "BRIDGE_COMPLETE" -> Bridge_complete
        | "DST_EXECUTED" -> Dst_executed
        | "DST_FALLBACK" -> Dst_fallback
        | "DONE" -> Done
        | "REFUND_PENDING" -> Refund_pending
        | "REFUNDED" -> Refunded
        | "AWAITING_ACTION" -> Awaiting_action
        | "NEEDS_ATTENTION" -> Needs_attention
        | other -> Other other

      let to_wire = function
        | Quoted -> "QUOTED"
        | Expired -> "EXPIRED"
        | Submitted -> "SUBMITTED"
        | Src_confirmed -> "SRC_CONFIRMED"
        | Bridge_pending -> "BRIDGE_PENDING"
        | Bridge_complete -> "BRIDGE_COMPLETE"
        | Dst_executed -> "DST_EXECUTED"
        | Dst_fallback -> "DST_FALLBACK"
        | Done -> "DONE"
        | Refund_pending -> "REFUND_PENDING"
        | Refunded -> "REFUNDED"
        | Awaiting_action -> "AWAITING_ACTION"
        | Needs_attention -> "NEEDS_ATTENTION"
        | Other other -> other
    end

    include T
    include Wire_json (T)
  end

  (** One tracked transfer. Fields of a side the tracker has not seen yet are
      [None]. A transfer that was only built, and is not on chain yet, has an
      [intentId] and may have no [transferId]. *)
  type transfer =
    { transferId: string option [@default None]
    ; intentId: string option [@default None]
    ; adapter: string
    ; state: State.t
    ; srcChainId: int option [@default None]
    ; dstChainId: int option [@default None]
    ; sender: string option [@default None]
    ; recipient: string option [@default None]
    ; finalRecipient: string option [@default None]
    ; tokenIn: string option [@default None]
    ; tokenOut: string option [@default None]
    ; amountIn: string option [@default None]
    ; amountOut: string option [@default None]
    ; srcTxHash: string option [@default None]
    ; dstTxHash: string option [@default None]
    ; refundTxHash: string option [@default None]
    ; fallback: bool [@default false]
    ; pendingAction: string option [@default None]
    ; attentionReason: string option [@default None]
    ; timestamps: int option Keyed.t [@default Keyed.empty] (** Unix seconds *)
    ; updatedAt: int option [@default None]
    ; ours: bool [@default false] (** started through LCX, not only observed *) }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/bridge/transfers]. *)
  type transfers_page =
    { wallet: string
    ; transfers: transfer list
    ; nextCursor: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type adapter_health =
    { fillsOurs: int [@default 0]
    ; fallbacksOurs: int [@default 0]
    ; fallbackRate: float option [@default None]
    ; quoteSuccessRate: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type chain_health =
    { head: int option [@default None]
    ; frontier: int option [@default None]
    ; lagBlocks: int option [@default None]
    ; lagSecs: float option [@default None]
    ; mode: string option [@default None]
    ; breakerOpen: bool [@default false]
    ; lastError: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/bridge/health]. [chains] is keyed by chain ID. *)
  type health =
    { enabled: bool
    ; adapters: adapter_health Keyed.t [@default Keyed.empty]
    ; chains: chain_health Keyed.t [@default Keyed.empty]
    ; overdueOurs: int [@default 0]
    ; attentionOurs: int [@default 0]
    ; awaitingOurs: int [@default 0] }
  [@@deriving yojson {strict= false}, sexp_of]
end

module Swap_history = struct
  (** One swap made through an LCX router. A [status] of ["reverted"] moved
      nothing: leave it out of volume. *)
  type row =
    { chainId: int
    ; txHash: string
    ; blockNumber: int
    ; blockTime: int (** Unix seconds *)
    ; logIndex: int option [@default None]
    ; user: string
    ; tokenIn: string option [@default None]
    ; tokenOut: string option [@default None]
    ; amountIn: string option [@default None]
    ; amountOut: string option [@default None]
    ; feeAmount: string option [@default None]
    ; integrator: string option [@default None]
    ; router: string
    ; routerKind: string option [@default None]
    ; method_: string option [@key "method"] [@default None]
    ; source: string option [@default None]
    ; status: string
    ; gasUsed: int option [@default None]
    ; toChainId: int option [@default None]
    ; bridgeTransferId: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** How far back one chain's history has been walked. Without it, no rows
      does not mean no swaps. *)
  type coverage =
    { chainId: int
    ; complete: bool
    ; fromBlock: int option [@default None]
    ; fromTime: int option [@default None]
    ; toBlock: int option [@default None]
    ; toTime: int option [@default None]
    ; targetFromBlock: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/swaps], newest first. *)
  type page =
    { address: string
    ; swaps: row list
    ; coverage: coverage list [@default []]
    ; nextCursor: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  type walker =
    { chainId: int
    ; mode: string option [@default None]
    ; head: int option [@default None]
    ; frontier: int option [@default None]
    ; coveredFrom: int option [@default None]
    ; backfillComplete: bool [@default false]
    ; backfillRemainingBlocks: int option [@default None]
    ; reorgs: int [@default 0]
    ; windowsOk: int [@default 0]
    ; windowsFailed: int [@default 0]
    ; lastError: string option [@default None] }
  [@@deriving yojson {strict= false}, sexp_of]

  (** [data] of [GET /v1/swaps/health]. *)
  type health =
    { enabled: bool
    ; chains: walker list }
  [@@deriving yojson {strict= false}, sexp_of]
end

(* ============================================================ *)
(* Derived views *)
(* ============================================================ *)

(** What identifies the hop's pool: its address, or the pool ID of a Uniswap
    v4 pool, which has no address. *)
let hop_pool (hop : hop) = Option.first_some hop.pool hop.poolId

(** Base-unit integer string to float. Precise enough for ratios and
    display, not for on-chain arithmetic. *)
let units_to_float s =
  match Float.of_string_opt (String.strip s) with
  | Some f when Float.is_finite f -> Ok f
  | Some _ | None -> Error (sprintf "invalid base-unit amount: %S" s)

let scale ~decimals units =
  let open Result.Let_syntax in
  let%map raw = units_to_float units in
    raw /. Float.(10. ** of_int decimals)

(** How the input is split across route legs: each leg with its share of
    [input.amount], 0.0 to 1.0. *)
let route_split (q : quote) : ((route * float) list, string) Result.t =
  let open Result.Let_syntax in
  let%bind total = units_to_float q.input.amount in
    match Float.(total > 0.) with
    | false -> Error "quote input amount must be positive"
    | true ->
      Result.all
        (List.map q.routes ~f:(fun (leg : route) ->
           let%map leg_in = units_to_float leg.amountIn in
             (leg, leg_in /. total)))

(** Execution price: output tokens per input token, in human units.
    Needs both sides' decimals. *)
let price (q : quote) : (float, string) Result.t =
  let open Result.Let_syntax in
  match q.input.decimals, q.output.decimals with
  | Some in_dec, Some out_dec ->
    let%bind in_amt = scale ~decimals:in_dec q.input.amount in
    let%bind out_amt = scale ~decimals:out_dec q.output.amount in
      (match Float.(in_amt > 0. && out_amt > 0.) with
       | true -> Ok (out_amt /. in_amt)
       | false -> Error "quote amounts must be positive")
  | None, _ | _, None -> Error "token decimals unknown, cannot price quote"

(** Seconds of validity left at [now] (Unix seconds); negative once expired. *)
let seconds_left (q : quote) ~now = q.expiresAt - now

(** Where the page after [page] starts, or [None] when it is the last. An empty
    page is not the end, whatever LCX's documentation says: rows it leaves out
    still count towards [limit], and can be all of a small page. An error if
    LCX promises more without moving forward, which would loop forever. *)
let next_offset (page : tokens_page) : (int option, string) Result.t =
  match page.hasMore, page.nextOffset with
  | false, _ -> Ok None
  | true, Some next when next > page.offset -> Ok (Some next)
  | true, (Some _ | None) ->
    Error (sprintf "tokens page at offset %d has more but no later offset" page.offset)
