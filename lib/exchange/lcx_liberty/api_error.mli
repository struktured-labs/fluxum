(** Every way an LCX Liberty call can fail. *)

open Core

(** [body], or its first bytes and its size when long. Keeps a failed decode
    from printing a whole quote or tokens page. *)
val excerpt : string -> string

(** What LCX attaches to a refusal beside its code and message. Fields keep
    their wire names; which are present depends on the code. Amounts are base
    units of the token being sold. *)
module Details : sig
  type t =
    { refusalReason: string option
      (** the stablecoin or RWA rule that refused the quote *)
    ; bestImpactPct: float option
    ; maxAmountIn: string option (** largest input LCX verified it can still quote *)
    ; maxAmountInImpactPct: float option
    ; comfortableAmountIn: string option (** largest verified at 5% impact or less *)
    ; comfortableImpactPct: float option
    ; fillsUpTo: string option (** stablecoin and RWA counterpart of [maxAmountIn] *)
    ; venues: string list (** venues of the best route that was refused *)
    ; unknownVenues: string list
    ; validVenues: string list
    ; parDeviationBps: float option
    ; maxParDeviationBps: float option
    ; refDeviationBps: float option
    ; maxRefDeviationBps: float option
    ; marketOpen: bool option
    ; spender: string option
    ; permit2: string option (** Permit2 contract, on [PERMIT_UNSUPPORTED] *) }
  [@@deriving sexp, compare, equal]
end

(** A failure the API described: stable [code], human [message]. *)
module Api : sig
  type t =
    { status: int
    ; code: string
    ; message: string
    ; retry_after: Time_ns.Span.t option (** from the [Retry-After] header *)
    ; details: Details.t }
  [@@deriving sexp, compare, equal]

  (** Read a [{"success": false, ...}] body. *)
  val of_json : ?retry_after:Time_ns.Span.t -> status:int -> Yojson.Safe.t -> t

  (** The key was refused: unknown, missing, or pinned to another IP or
      origin. Retrying will not help. *)
  val is_unauthorized : t -> bool

  (** Too many requests just now; back off and retry. *)
  val is_rate_limited : t -> bool

  (** The month's calls are spent. Also HTTP 429, but retrying cannot help. *)
  val is_quota_exceeded : t -> bool

  (** The pair or size could not be routed; a smaller amount may work. *)
  val is_no_liquidity : t -> bool

  val is_quote_expired : t -> bool
end

type http = [`Http of int * string]
type json = [`Json_parse of string]
type api_error = [`Api_error of string]
type api = [`Api of Api.t]

type unauthorized =
  [ `Missing_api_key (** no key configured; nothing was sent *)
  | `Unauthorized of Api.t ]

type transport =
  [ `Timeout of Time_ns.Span.t
  | `Network of exn ]

type t =
  [ http
  | json
  | api_error
  | api
  | unauthorized
  | transport ]
[@@deriving sexp_of]

(** [`Unauthorized] or [`Api], by what the failure means. *)
val of_api : Api.t -> [> `Unauthorized of Api.t | `Api of Api.t]

(** One line for a person, keeping LCX's own message. *)
val to_string : t -> string
