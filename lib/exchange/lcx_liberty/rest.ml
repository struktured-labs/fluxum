(** LCX Liberty DEX REST API (read-only quote path)

    LCX Liberty DEX is an EVM DEX aggregator. One [POST /v1/quote] returns a
    priced route (split across pools, pinned to a block), and [POST /v1/swap]
    returns the same quote plus unsigned calldata for the taker's wallet.

    This module only {e reads}: it requests quotes, routes, tokens and chains,
    and returns the calldata from [/v1/swap] as data. It never signs, never
    broadcasts ([/v1/submit] is deliberately not bound), and never holds a
    private key.

    Wire format, from LCX's public docs at https://dex.lcx.com/docs and the
    types shipped in the [lcx-liberty-sdk] npm package (1.10.1):
    - Base URL [https://swap-api.lcx.com], every path under [/v1]
    - [Authorization: Bearer <key>]; JSON bodies
    - Every response is [{"success": bool, "data": ...}] on success or
      [{"success": false, "code": ..., "message": ...}] on failure. A
      [success: false] body can arrive with HTTP 200, so the envelope, not the
      status, decides.
    - Amounts are base-unit integer strings, in and out. *)

open Core
open Async

(* ============================================================ *)
(* Error Types *)
(* ============================================================ *)

module Error = struct
  (** A failure the API described: stable [code], human [message]. *)
  module Api = struct
    type t =
      { status: int
      ; code: string
      ; message: string }
    [@@deriving sexp, compare, equal]

    let is_rate_limited t =
      match t.code with
      | "RATE_LIMITED" | "QUOTA_EXCEEDED" | "TEMPORARILY_BLOCKED" -> true
      | _ -> t.status = 429

    (** The pair or size could not be routed; a smaller amount may work. *)
    let is_no_liquidity t =
      match t.code with
      | "no_route" | "insufficient_liquidity" | "impact_too_high" -> true
      | _ -> false

    let is_quote_expired t = String.equal t.code "QUOTE_EXPIRED" || t.status = 410
  end

  type http = [`Http of int * string]
  type json = [`Json_parse of string]
  type api_error = [`Api_error of string]
  type api = [`Api of Api.t]
  type unauthorized = [`Unauthorized]

  type t =
    [ http
    | json
    | api_error
    | api
    | unauthorized ]

  let sexp_of_t = function
    | `Http (code, msg) ->
      Sexp.List [Sexp.Atom "Http"; Sexp.Atom (sprintf "%d: %s" code msg)]
    | `Json_parse msg -> Sexp.List [Sexp.Atom "Json_parse"; Sexp.Atom msg]
    | `Api_error msg -> Sexp.List [Sexp.Atom "Api_error"; Sexp.Atom msg]
    | `Api api -> Sexp.List [Sexp.Atom "Api"; Api.sexp_of_t api]
    | `Unauthorized ->
      Sexp.List
        [ Sexp.Atom "Unauthorized"
        ; Sexp.Atom (sprintf "API key required (set %s)" Cfg.api_key_env_var) ]

  let to_string t = Sexp.to_string_hum (sexp_of_t t)
end

(* ============================================================ *)
(* Constants *)
(* ============================================================ *)

(** Chain IDs the aggregator indexes, keyed as [/v1/chains] keys them.
    A convenience, not a gate: [chains] says what is served right now. *)
module Chains = struct
  let all =
    [ ("ethereum", 1)
    ; ("optimism", 10)
    ; ("bnb", 56)
    ; ("polygon", 137)
    ; ("robinhood", 4663)
    ; ("base", 8453)
    ; ("arbitrum", 42161)
    ; ("avalanche", 43114)
    ; ("unichain", 130)
    ; ("monad", 143)
    ; ("hyperevm", 999)
    ; ("arc", 5042)
    ; ("worldchain", 480)
    ; ("cronos", 25)
    ; ("ink", 57073)
    ; ("linea", 59144)
    ; ("soneium", 1868)
    ; ("plasma", 9745)
    ; ("megaeth", 4326)
    ; ("gnosis", 100)
    ; ("sonic", 146)
    ; ("zksync", 324) ]

  let of_key key = List.Assoc.find all ~equal:String.equal (String.lowercase key)
end

module Tokens = struct
  (** The zero address, which every endpoint treats as the chain's native asset. *)
  let native = "0x0000000000000000000000000000000000000000"

  (* Ethereum Mainnet *)
  let weth = "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2"
  let usdc = "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"
  let usdt = "0xdAC17F958D2ee523a2206206994597C13D831ec7"
  let wbtc = "0x2260FAC5E5542a773Aa44fBCfeDf7C193bc2C599"
end

(* ============================================================ *)
(* Response Types *)
(* ============================================================ *)

module Types = struct
  (** Sell side of a quote. [decimals] is [None] for a token the index has none for. *)
  type input =
    { token: string
    ; amount: string (** base units *)
    ; decimals: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** Buy side of a quote. [minimumAmount] is the on-chain floor implied by
      [slippageBps]; the router reverts below it. *)
  type output =
    { token: string
    ; amount: string (** base units, after fee *)
    ; minimumAmount: string (** base units *)
    ; decimals: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** One pool hop. The symbol/decimals fields are named in LCX's docs but not
      in the SDK's [Hop] type, so they are optional. *)
  type hop =
    { pool: string [@default ""]
    ; dex: string [@default ""]
    ; family: string [@default ""]
    ; tokenIn: string [@default ""]
    ; tokenOut: string [@default ""]
    ; tokenInSymbol: string option [@default None]
    ; tokenOutSymbol: string option [@default None]
    ; tokenInDecimals: int option [@default None]
    ; tokenOutDecimals: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** One leg of the split: its share of the input, its output and its path. *)
  type route =
    { amountIn: string
    ; amountOut: string
    ; hops: hop list [@default []] }
  [@@deriving yojson {strict= false}, sexp]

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
  [@@deriving yojson {strict= false}, sexp]

  (** A priced route. Quotes expire 120 seconds after [createdAt]. *)
  type quote =
    { quoteId: string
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
    ; spender: string option [@default None] (** router contract to approve *)
    ; stale: bool [@default false] (** index was behind the chain head *)
    ; fee: fee option [@default None]
    ; nativeIn: bool [@default false]
    ; nativeOut: bool [@default false]
    ; otcRecommended: bool [@default false]
    ; usdValueIn: float option [@default None]
    ; usdValueOut: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** [data] of [POST /v1/quote]. *)
  type quote_response = {quote: quote} [@@deriving yojson {strict= false}, sexp]

  (** Unsigned calldata, ready for a wallet's [sendTransaction]. Returned as
      data only; this library never signs or sends it. *)
  type transaction =
    { to_: string [@key "to"]
    ; data: string
    ; value: string
    ; chainId: int option [@default None]
    ; deadline: string option [@default None]
    ; minAmountOut: string option [@default None]
    ; routerDeployed: bool option [@default None]
      (** [Some false]: no router on this chain, nothing to send *) }
  [@@deriving yojson {strict= false}, sexp]

  (** [data] of [POST /v1/swap]: the quote plus its calldata. [permitData]
      (EIP-2612 typed data, when the input token supports it) is not parsed. *)
  type swap =
    { quote: quote
    ; transaction: transaction }
  [@@deriving yojson {strict= false}, sexp]

  type token =
    { address: string
    ; symbol: string
    ; name: string [@default ""]
    ; decimals: int
    ; chainId: int option [@default None]
    ; logo: string option [@default None]
    ; listed: bool option [@default None]
      (** LCX vouches the contract is the token its symbol claims *)
    ; verified: bool option [@default None]
    ; thinLiquidity: bool option [@default None]
    ; poolCount: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** [data] of [GET /v1/tokens]. *)
  type tokens_page =
    { tokens: token list
    ; hasMore: bool [@default false]
    ; nextOffset: int option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  type chain =
    { chainId: int
    ; key: string
    ; name: string
    ; nativeSymbol: string [@default ""]
    ; available: bool [@default true]
    ; ageSeconds: float option [@default None] }
  [@@deriving yojson {strict= false}, sexp]

  (** [data] of [GET /v1/chains]. *)
  type chains_response = {chains: chain list} [@@deriving yojson {strict= false}, sexp]

  (* ---------------------------------------------------------- *)
  (* Derived views *)
  (* ---------------------------------------------------------- *)

  (** Base-unit integer string to float. Precise enough for ratios and
      display, not for on-chain arithmetic. *)
  let units_to_float s =
    match Float.of_string_opt (String.strip s) with
    | Some f when Float.is_finite f -> Ok f
    | Some _ | None -> Error (sprintf "invalid base-unit amount: %S" s)

  let scale ~decimals units =
    let open Result.Let_syntax in
    let%bind raw = units_to_float units in
      Ok (raw /. Float.(10. ** of_int decimals))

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
end

(* ============================================================ *)
(* Envelope decoding (pure, unit-tested) *)
(* ============================================================ *)

let api_error_of_body ~status json : Error.Api.t =
  let str key =
    match Yojson.Safe.Util.member key json with
    | `String s -> Some s
    | _ -> None
  in
  let code =
    (* [error] repeats [code] for older tooling *)
    Option.first_some (str "code") (str "error")
    |> Option.value ~default:(sprintf "http_%d" status)
  in
  let message = str "message" |> Option.value ~default:(sprintf "Request failed (%d)" status) in
    {status; code; message}

(** Decode an HTTP response into the envelope's [data], or an error.
    The envelope decides success; a [success: false] body is an error even
    with HTTP 200. *)
let decode_response ~status ~body : (Yojson.Safe.t, [> Error.t]) result =
  match Yojson.Safe.from_string body with
  | exception _ ->
    (match status with
     | 401 -> Error `Unauthorized
     | s when s >= 400 -> Error (`Http (s, body))
     | _ -> Error (`Json_parse body))
  | `Assoc fields as json ->
    (match List.Assoc.find fields ~equal:String.equal "success", status with
     | Some (`Bool true), _ -> Ok (Yojson.Safe.Util.member "data" json)
     | _, 401 -> Error `Unauthorized
     | _, _ -> Error (`Api (api_error_of_body ~status json)))
  | _ ->
    (match status with
     | 401 -> Error `Unauthorized
     | s when s >= 400 -> Error (`Http (s, body))
     | _ -> Error (`Json_parse body))

let parse of_yojson json =
  match of_yojson json with
  | Ok v -> Ok v
  | Error e -> Error (`Json_parse (sprintf "%s in %s" e (Yojson.Safe.to_string json)))

let parse_quote_response json = parse Types.quote_response_of_yojson json
let parse_swap json = parse Types.swap_of_yojson json
let parse_tokens_page json = parse Types.tokens_page_of_yojson json
let parse_chains json = parse Types.chains_response_of_yojson json

(* ============================================================ *)
(* Request bodies (pure, unit-tested) *)
(* ============================================================ *)

(** How much to sell: base units ([amountIn], the standard form) or human
    units ([amount], scaled by the token's own decimals). *)
module Sell = struct
  type t =
    | Base_units of string
    | Human of string
  [@@deriving sexp, compare, equal]

  let to_field = function
    | Base_units s -> ("amountIn", `String s)
    | Human s -> ("amount", `String s)
end

let opt_field key f = function
  | None -> []
  | Some v -> [(key, f v)]

let quote_body
  ~chain_id
  ~token_in
  ~token_out
  ~(sell : Sell.t)
  ?slippage_bps
  ?integrator
  ?include_unexecutable
  ()
  : Yojson.Safe.t
  =
  `Assoc
    ([ ("chainId", `Int chain_id)
     ; ("tokenIn", `String token_in)
     ; ("tokenOut", `String token_out)
     ; Sell.to_field sell ]
     @ opt_field "slippageBps" (fun b -> `Int b) slippage_bps
     @ opt_field "integrator" (fun s -> `String s) integrator
     @ opt_field "includeUnexecutable" (fun b -> `Bool b) include_unexecutable)

let swap_body
  ~chain_id
  ~token_in
  ~token_out
  ~sell
  ~taker
  ?slippage_bps
  ?deadline_secs
  ?integrator
  ()
  : Yojson.Safe.t
  =
  match quote_body ~chain_id ~token_in ~token_out ~sell ?slippage_bps ?integrator () with
  | `Assoc fields ->
    `Assoc
      (fields
       @ [("taker", `String taker)]
       @ opt_field "deadlineSecs" (fun s -> `Int s) deadline_secs)
  | other -> other

(* ============================================================ *)
(* HTTP Client *)
(* ============================================================ *)

let request
  (module Cfg : Cfg.S)
  ~(meth : [`GET | `POST])
  ~path
  ?params
  ?body
  ()
  : (Yojson.Safe.t, [> Error.t]) result Deferred.t
  =
  match Cfg.api_key with
  | None -> Deferred.return (Error `Unauthorized)
  | Some api_key ->
    let base_uri = Uri.of_string Cfg.api_url in
    let uri = Uri.with_path base_uri (Uri.path base_uri ^ path) in
    let uri =
      match params with
      | None -> uri
      | Some p -> Uri.add_query_params' uri p
    in
    let headers =
      Cohttp.Header.of_list
        [ ("Authorization", sprintf "Bearer %s" api_key)
        ; ("Accept", "application/json")
        ; ("Content-Type", "application/json") ]
    in
      Monitor.try_with (fun () ->
        let%bind response, resp_body =
          match meth with
          | `GET -> Cohttp_async.Client.get ~headers uri
          | `POST ->
            let body =
              Option.value_map body ~default:"{}" ~f:(fun json -> Yojson.Safe.to_string json)
              |> Cohttp_async.Body.of_string
            in
              Cohttp_async.Client.post ~headers ~body uri
        in
        let%map body_str = Cohttp_async.Body.to_string resp_body in
          (response, body_str))
      >>| function
      | Error exn -> Error (`Http (0, Exn.to_string exn))
      | Ok (response, body_str) ->
        let status = Cohttp.Code.code_of_status (Cohttp.Response.status response) in
          decode_response ~status ~body:body_str

(* ============================================================ *)
(* API Endpoints (read-only) *)
(* ============================================================ *)

(** [POST /v1/quote]: best route and expected output. Nothing is executed. *)
let quote
  cfg
  ~token_in
  ~token_out
  ~sell
  ?slippage_bps
  ?integrator
  ?include_unexecutable
  ()
  : (Types.quote, [> Error.t]) result Deferred.t
  =
  let (module C : Cfg.S) = cfg in
  let body =
    quote_body
      ~chain_id:C.chain_id
      ~token_in
      ~token_out
      ~sell
      ?slippage_bps
      ?integrator
      ?include_unexecutable
      ()
  in
    request cfg ~meth:`POST ~path:"/v1/quote" ~body ()
    >>| Result.bind ~f:parse_quote_response
    >>| Result.map ~f:(fun (r : Types.quote_response) -> r.quote)

(** [POST /v1/swap]: a fresh quote plus unsigned calldata for [taker].
    Read-only on our side: the transaction is returned, not signed or sent. *)
let swap
  cfg
  ~token_in
  ~token_out
  ~sell
  ~taker
  ?slippage_bps
  ?deadline_secs
  ?integrator
  ()
  : (Types.swap, [> Error.t]) result Deferred.t
  =
  let (module C : Cfg.S) = cfg in
  let body =
    swap_body
      ~chain_id:C.chain_id
      ~token_in
      ~token_out
      ~sell
      ~taker
      ?slippage_bps
      ?deadline_secs
      ?integrator
      ()
  in
    request cfg ~meth:`POST ~path:"/v1/swap" ~body () >>| Result.bind ~f:parse_swap

(** [GET /v1/tokens]: one page of tokens on the configured chain. *)
let tokens
  cfg
  ?search
  ?offset
  ?limit
  ()
  : (Types.tokens_page, [> Error.t]) result Deferred.t
  =
  let (module C : Cfg.S) = cfg in
  let params =
    [("chainId", Int.to_string C.chain_id)]
    @ opt_field "search" Fn.id search
    @ opt_field "offset" Int.to_string offset
    @ opt_field "limit" Int.to_string limit
  in
    request cfg ~meth:`GET ~path:"/v1/tokens" ~params () >>| Result.bind ~f:parse_tokens_page

(** [GET /v1/chains]: served chains and index freshness. Free of quota. *)
let chains cfg : (Types.chain list, [> Error.t]) result Deferred.t =
  request cfg ~meth:`GET ~path:"/v1/chains" ()
  >>| Result.bind ~f:parse_chains
  >>| Result.map ~f:(fun (r : Types.chains_response) -> r.chains)

(** Two-sided synthetic book from quotes: sell [amount] (human units) of
    [base_token] for [quote_token], then sell that output back. *)
let order_book cfg ~base_token ~quote_token ~amount
  : (Types.quote * Types.quote, [> Error.t]) result Deferred.t
  =
  let open Deferred.Result.Let_syntax in
  let%bind sell_q =
    quote cfg ~token_in:base_token ~token_out:quote_token ~sell:(Sell.Human amount) ()
  in
  let%map buy_q =
    quote
      cfg
      ~token_in:quote_token
      ~token_out:base_token
      ~sell:(Sell.Base_units sell_q.output.amount)
      ()
  in
    (sell_q, buy_q)
