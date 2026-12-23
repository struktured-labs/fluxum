open Core

(** Longest piece of a response body quoted in an error. A quote is several
    kilobytes and a tokens page over a hundred. *)
let max_excerpt = 200

let excerpt body =
  match String.length body <= max_excerpt with
  | true -> body
  | false ->
    sprintf "%s... (%d bytes)" (String.prefix body max_excerpt) (String.length body)

module Details = struct
  type t =
    { refusalReason: string option [@sexp.option]
    ; bestImpactPct: float option [@sexp.option]
    ; maxAmountIn: string option [@sexp.option]
    ; maxAmountInImpactPct: float option [@sexp.option]
    ; comfortableAmountIn: string option [@sexp.option]
    ; comfortableImpactPct: float option [@sexp.option]
    ; fillsUpTo: string option [@sexp.option]
    ; venues: string list [@sexp.list]
    ; unknownVenues: string list [@sexp.list]
    ; validVenues: string list [@sexp.list]
    ; parDeviationBps: float option [@sexp.option]
    ; maxParDeviationBps: float option [@sexp.option]
    ; refDeviationBps: float option [@sexp.option]
    ; maxRefDeviationBps: float option [@sexp.option]
    ; marketOpen: bool option [@sexp.option]
    ; spender: string option [@sexp.option]
    ; permit2: string option [@sexp.option] }
  [@@deriving sexp, compare, equal]

  (* Field by field, so one oddly typed extra never costs the caller the error
     it was attached to. *)
  let of_json json =
    let member key = Yojson.Safe.Util.member key in
    let text = function
      | `String s -> Some s
      | _ -> None
    in
    let number = function
      | `Float f -> Some f
      | `Int i -> Some (Float.of_int i)
      | _ -> None
    in
    let flag = function
      | `Bool b -> Some b
      | _ -> None
    in
    let texts = function
      | `List items -> List.filter_map items ~f:text
      | _ -> []
    in
    (* [PERMIT_UNSUPPORTED] nests its extras under [data] *)
    let data =
      match member "data" json with
      | `Assoc _ as data -> data
      | _ -> `Assoc []
    in
      { refusalReason= text (member "refusalReason" json)
      ; bestImpactPct= number (member "bestImpactPct" json)
      ; maxAmountIn= text (member "maxAmountIn" json)
      ; maxAmountInImpactPct= number (member "maxAmountInImpactPct" json)
      ; comfortableAmountIn= text (member "comfortableAmountIn" json)
      ; comfortableImpactPct= number (member "comfortableImpactPct" json)
      ; fillsUpTo= text (member "fillsUpTo" json)
      ; venues= texts (member "venues" json)
      ; unknownVenues= texts (member "unknownVenues" json)
      ; validVenues= texts (member "validVenues" json)
      ; parDeviationBps= number (member "parDeviationBps" json)
      ; maxParDeviationBps= number (member "maxParDeviationBps" json)
      ; refDeviationBps= number (member "refDeviationBps" json)
      ; maxRefDeviationBps= number (member "maxRefDeviationBps" json)
      ; marketOpen= flag (member "marketOpen" json)
      ; spender= text (member "spender" data)
      ; permit2= text (member "permit2" data) }
end

module Api = struct
  type t =
    { status: int
    ; code: string
    ; message: string
    ; retry_after: Time_ns.Span.t option [@sexp.option]
    ; details: Details.t }
  [@@deriving sexp, compare, equal]

  let of_json ?retry_after ~status json =
    let text key =
      match Yojson.Safe.Util.member key json with
      | `String s -> Some s
      | _ -> None
    in
      { status
      ; code=
          (* [error] repeats [code] for older tooling *)
          Option.first_some (text "code") (text "error")
          |> Option.value ~default:(sprintf "http_%d" status)
      ; message=
          Option.value (text "message") ~default:(sprintf "Request failed (%d)" status)
      ; retry_after
      ; details= Details.of_json json }

  let is_unauthorized t =
    match t.code with
    | "INVALID_API_KEY" | "API_KEY_REQUIRED" | "IP_NOT_ALLOWED" | "ORIGIN_NOT_ALLOWED" ->
      true
    | _ -> t.status = 401

  let is_quota_exceeded t = String.equal t.code "QUOTA_EXCEEDED"

  let is_rate_limited t =
    match t.code with
    | "RATE_LIMITED" | "TEMPORARILY_BLOCKED" -> true
    | _ -> t.status = 429 && not (is_quota_exceeded t)

  let is_no_liquidity t =
    match t.code with
    | "no_route" | "insufficient_liquidity" | "impact_too_high" -> true
    | _ -> false

  let is_quote_expired t = String.equal t.code "QUOTE_EXPIRED" || t.status = 410

  let to_string t =
    let retry =
      Option.value_map t.retry_after ~default:"" ~f:(fun span ->
        sprintf " (retry after %s)" (Time_ns.Span.to_string_hum span))
    in
      sprintf "%s (HTTP %d): %s%s" t.code t.status t.message retry
end

type http = [`Http of int * string] [@@deriving sexp_of]
type json = [`Json_parse of string] [@@deriving sexp_of]
type api_error = [`Api_error of string] [@@deriving sexp_of]
type api = [`Api of Api.t] [@@deriving sexp_of]

type unauthorized =
  [ `Missing_api_key
  | `Unauthorized of Api.t ]
[@@deriving sexp_of]

type transport =
  [ `Timeout of Time_ns.Span.t
  | `Network of exn ]
[@@deriving sexp_of]

type t =
  [ http
  | json
  | api_error
  | api
  | unauthorized
  | transport ]
[@@deriving sexp_of]

let of_api api =
  match Api.is_unauthorized api with
  | true -> `Unauthorized api
  | false -> `Api api

let to_string : t -> string = function
  | `Http (status, body) -> sprintf "HTTP %d: %s" status body
  | `Json_parse msg -> sprintf "unexpected response: %s" msg
  | `Api_error msg -> msg
  | `Api api | `Unauthorized api -> Api.to_string api
  | `Missing_api_key -> sprintf "API key required (set %s)" Cfg.api_key_env_var
  | `Timeout span -> sprintf "no response within %s" (Time_ns.Span.to_string_hum span)
  | `Network exn -> sprintf "network error: %s" (excerpt (Exn.to_string exn))
