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

(* ============================================================ *)
(* Constants *)
(* ============================================================ *)

module Chains = struct
  type t =
    { key: string
    ; chain_id: int
    ; native_symbol: string }
  [@@deriving sexp, compare, equal]

  let all =
    [ ("ethereum", 1, "ETH")
    ; ("optimism", 10, "ETH")
    ; ("bnb", 56, "BNB")
    ; ("polygon", 137, "POL")
    ; ("robinhood", 4663, "ETH")
    ; ("base", 8453, "ETH")
    ; ("arbitrum", 42161, "ETH")
    ; ("avalanche", 43114, "AVAX")
    ; ("unichain", 130, "ETH")
    ; ("monad", 143, "MON")
    ; ("hyperevm", 999, "HYPE")
    ; ("arc", 5042, "USDC")
    ; ("worldchain", 480, "ETH")
    ; ("cronos", 25, "CRO")
    ; ("ink", 57073, "ETH")
    ; ("linea", 59144, "ETH")
    ; ("soneium", 1868, "ETH")
    ; ("plasma", 9745, "XPL")
    ; ("megaeth", 4326, "ETH")
    ; ("gnosis", 100, "XDAI")
    ; ("sonic", 146, "S")
    ; ("zksync", 324, "ETH") ]
    |> List.map ~f:(fun (key, chain_id, native_symbol) -> {key; chain_id; native_symbol})

  let of_key key =
    List.find_map all ~f:(fun t ->
      Option.some_if (String.equal t.key (String.lowercase key)) t.chain_id)

  let native_symbol chain_id =
    List.find_map all ~f:(fun t -> Option.some_if (t.chain_id = chain_id) t.native_symbol)
end

module Tokens = struct
  let native = "0x0000000000000000000000000000000000000000"
  let weth = "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2"
  let usdc = "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"
  let usdt = "0xdAC17F958D2ee523a2206206994597C13D831ec7"
  let wbtc = "0x2260FAC5E5542a773Aa44fBCfeDf7C193bc2C599"
end

module Idempotency_key = struct
  type t = string

  let max_length = 128

  let of_string key =
    let visible_ascii c = Char.between c ~low:'!' ~high:'~' in
      match
        (not (String.is_empty key))
        && String.length key <= max_length
        && String.for_all key ~f:visible_ascii
      with
      | true -> Ok key
      | false ->
        Error
          (sprintf "idempotency key must be 1 to %d visible ASCII characters" max_length)

  let to_string = Fn.id
end

(* ============================================================ *)
(* Decoding *)
(* ============================================================ *)

let parse of_yojson json : (_, [> Error.json]) result =
  Result.map_error (of_yojson json) ~f:(fun e ->
    `Json_parse (sprintf "%s in %s" e (Error.excerpt (Yojson.Safe.to_string json))))

let decode_response ?retry_after ~status ~body () : (Yojson.Safe.t, [> Error.t]) result =
  let failure json = Error (Error.of_api (Error.Api.of_json ?retry_after ~status json)) in
    match Yojson.Safe.from_string body with
    | `Assoc fields as json ->
      (match List.Assoc.find fields ~equal:String.equal "success" with
       | Some (`Bool true) -> Ok (Yojson.Safe.Util.member "data" json)
       | Some _ | None -> failure json)
    | _ | (exception Yojson.Json_error _) ->
      (match status with
       | 401 -> failure (`Assoc [("message", `String (Error.excerpt body))])
       | status when status >= 400 -> Error (`Http (status, Error.excerpt body))
       | _ -> Error (`Json_parse (Error.excerpt body)))

(* ============================================================ *)
(* HTTP *)
(* ============================================================ *)

type raw =
  { status: int
  ; body: string
  ; retry_after: Time_ns.Span.t option }

(* [Retry-After] in seconds. Its HTTP-date form is not used by LCX. *)
let retry_after response =
  let open Option.Let_syntax in
  let%bind value = Cohttp.Header.get (Cohttp.Response.headers response) "retry-after" in
  let%bind seconds = Int.of_string_opt (String.strip value) in
    Option.some_if (seconds >= 0) (Time_ns.Span.of_int_sec seconds)

let send (module Cfg : Cfg.S) ~headers ~meth ~path ~query ~body : raw response =
  let base = Uri.of_string Cfg.api_url in
  let root = String.rstrip (Uri.path base) ~drop:(Char.equal '/') in
  let uri = Uri.add_query_params' (Uri.with_path base (root ^ path)) query in
  let headers = Cohttp.Header.of_list (("Accept", "application/json") :: headers) in
  let finished = Ivar.create () in
  let exchange () =
    let interrupt = Ivar.read finished in
    let%bind response, response_body =
      match body with
      | None -> Cohttp_async.Client.call ~interrupt ~headers meth uri
      | Some json ->
        let headers = Cohttp.Header.add headers "Content-Type" "application/json" in
        let body = Cohttp_async.Body.of_string (Yojson.Safe.to_string json) in
          Cohttp_async.Client.call ~interrupt ~headers ~body meth uri
    in
    (* Closing the body closes its connection. A server that stalls before its
       headers keeps the socket until it hangs up: cohttp offers no handle. *)
    let chunks = Cohttp_async.Body.to_pipe response_body in
      upon interrupt (fun () -> Pipe.close_read chunks);
    let%map body = Pipe.fold chunks ~init:[] ~f:(fun read chunk -> return (chunk :: read)) in
    let body = String.concat (List.rev body) in
      { status= Cohttp.Code.code_of_status (Cohttp.Response.status response)
      ; body
      ; retry_after= retry_after response }
  in
    (* [rest] catches what an abandoned request raises after the deadline: the
       caller already has its [`Timeout]. *)
    Monitor.try_with
      ~extract_exn:true
      ~rest:(`Call (fun (_ : exn) -> ()))
      (fun () -> Clock_ns.with_timeout Cfg.timeout (exchange ()))
    >>| fun outcome ->
    Ivar.fill_exn finished ();
    match outcome with
    | Ok (`Result raw) -> Ok raw
    | Ok `Timeout -> Error (`Timeout Cfg.timeout)
    | Error exn -> Error (`Network exn)

let request
  (module Cfg : Cfg.S)
  ?(headers = [])
  ?(query = [])
  ?body
  meth
  path
  of_yojson
  : _ response
  =
  match Cfg.api_key with
  | None -> return (Error `Missing_api_key)
  | Some api_key ->
    let headers = ("Authorization", sprintf "Bearer %s" api_key) :: headers in
      send (module Cfg) ~headers ~meth ~path ~query ~body
      >>| Result.bind ~f:(fun {status; body; retry_after} ->
        decode_response ?retry_after ~status ~body ()
        |> Result.bind ~f:(parse of_yojson))

let get cfg ?query path of_yojson = request cfg ?query `GET path of_yojson
let post cfg ?headers path body of_yojson = request cfg ?headers ~body `POST path of_yojson

(* [/health] and [/ready] take no key and answer without the envelope. An
   unready service can answer 503 with the same body, so the body decides. *)
let get_status_page cfg path of_yojson : _ response =
  send cfg ~headers:[] ~meth:`GET ~path ~query:[] ~body:None
  >>| Result.bind ~f:(fun {status; body; retry_after} ->
    let decoded =
      match Yojson.Safe.from_string body with
      | json -> parse of_yojson json
      | exception Yojson.Json_error e -> Error (`Json_parse e)
    in
      match decoded, status with
      | Ok page, _ -> Ok page
      | Error e, 200 -> Error e
      | Error _, _ ->
        (match decode_response ?retry_after ~status ~body () with
         | Error e -> Error e
         | Ok _ -> Error (`Http (status, Error.excerpt body))))

let opt key to_string value =
  Option.to_list value |> List.map ~f:(fun v -> (key, to_string v))

let chain_id (module Cfg : Cfg.S) = Cfg.chain_id
let chain_param cfg = ("chainId", Int.to_string (chain_id cfg))

(* ============================================================ *)
(* Service and account *)
(* ============================================================ *)

let health cfg = get_status_page cfg "/health" Types.health_of_yojson
let ready cfg = get_status_page cfg "/ready" Types.readiness_of_yojson

let chains cfg =
  get cfg "/v1/chains" Types.chains_response_of_yojson
  >>| Result.map ~f:(fun (r : Types.chains_response) -> r.chains)

let venues cfg =
  get cfg ~query:[chain_param cfg] "/v1/venues" Types.venues_response_of_yojson
  >>| Result.map ~f:(fun (r : Types.venues_response) -> r.venues)

let usage cfg = get cfg "/v1/usage" Types.usage_of_yojson

let plans cfg =
  get cfg "/v1/plans" Types.plans_response_of_yojson
  >>| Result.map ~f:(fun (r : Types.plans_response) -> r.plans)

let stats cfg = get cfg "/v1/stats" Types.stats_of_yojson

(* ============================================================ *)
(* Tokens and prices *)
(* ============================================================ *)

let max_tokens_per_page = 200

let tokens cfg ?search ?offset ?limit () =
  let query =
    chain_param cfg
    :: (opt "search" Fn.id search
        @ opt "offset" Int.to_string offset
        @ opt "limit" Int.to_string limit)
  in
    get cfg ~query "/v1/tokens" Types.tokens_page_of_yojson

module Token_listing = struct
  type t =
    { tokens: Types.token list
    ; next_offset: int option }
end

let default_max_tokens = 2_000

let is_rate_limited : Error.t -> bool = function
  | `Api api -> Error.Api.is_rate_limited api
  | `Http _
  | `Json_parse _
  | `Api_error _
  | `Missing_api_key
  | `Unauthorized _
  | `Timeout _
  | `Network _ -> false

let all_tokens cfg ?search ?(max_tokens = default_max_tokens) () =
  let limiter =
    Exchange_common.Rate_limiter.(create ~config:Configs.lcx_liberty_free ())
  in
  let fetch ~offset ~limit =
    Exchange_common.Rate_limiter.with_rate_limit_retry limiter ~is_rate_limited ~f:(fun () ->
      tokens cfg ?search ~offset ~limit ())
  in
  let finish ~pages ~next_offset =
    {Token_listing.tokens= List.concat (List.rev pages); next_offset}
  in
  let rec walk ~pages ~count ~offset =
    match max_tokens - count with
    | room when room <= 0 -> return (Ok (finish ~pages ~next_offset:(Some offset)))
    | room ->
      let open Deferred.Result.Let_syntax in
      let%bind page = fetch ~offset ~limit:(Int.min room max_tokens_per_page) in
      let pages = page.tokens :: pages in
        (match Types.next_offset page with
         | Error e -> Deferred.return (Error (`Json_parse e))
         | Ok None -> return (finish ~pages ~next_offset:None)
         | Ok (Some offset) ->
           walk ~pages ~count:(count + List.length page.tokens) ~offset)
  in
    walk ~pages:[] ~count:0 ~offset:0

let price cfg ~token =
  get cfg ~query:[chain_param cfg; ("token", token)] "/v1/price" Types.price_of_yojson

let prices cfg ~tokens =
  post
    cfg
    "/v1/prices"
    (Body.prices ~chain_id:(chain_id cfg) ~tokens)
    Types.price_batch_of_yojson

let price_history cfg ~token ~day =
  let query = [chain_param cfg; ("token", token); ("day", Date.to_string day)] in
    get cfg ~query "/v1/price/history" Types.historic_price_of_yojson

(* ============================================================ *)
(* Approvals *)
(* ============================================================ *)

let allowance cfg ~token ~taker ~amount =
  let query = [chain_param cfg; ("token", token); ("taker", taker); ("amount", amount)] in
    get cfg ~query "/v1/allowance" Types.allowance_of_yojson

let permit cfg ~token ~owner =
  post
    cfg
    "/v1/permit"
    (Body.permit ~chain_id:(chain_id cfg) ~token ~owner)
    Types.typed_data_of_yojson

(* ============================================================ *)
(* Quotes and unsigned swaps *)
(* ============================================================ *)

let quote
  cfg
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
  let body =
    Body.quote
      ~chain_id:(chain_id cfg)
      ~token_in
      ~token_out
      ~sell
      ?decimals
      ?slippage_bps
      ?integrator
      ?include_unexecutable
      ?venue_filter
      ()
  in
    post cfg "/v1/quote" body Types.quote_response_of_yojson
    >>| Result.map ~f:(fun (r : Types.quote_response) -> r.quote)

let swap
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
  ()
  =
  let body =
    Body.swap
      ~chain_id:(chain_id cfg)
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
  in
    post cfg "/v1/swap" body Types.swap_of_yojson

let build cfg ~quote_id ~recipient ?slippage_bps ?deadline_secs () =
  post
    cfg
    "/v1/build"
    (Body.build ~quote_id ~recipient ?slippage_bps ?deadline_secs ())
    Types.transaction_of_yojson

let order_book cfg ~base_token ~quote_token ~amount =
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

(* ============================================================ *)
(* Cross-chain *)
(* ============================================================ *)

module Cross_chain = struct
  let quote
    cfg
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
    let body =
      Body.cross_chain_quote
        ~chain_id:(chain_id cfg)
        ~to_chain_id
        ~token_in
        ~token_out
        ~sell
        ~recipient
        ?decimals
        ?slippage_bps
        ?integrator
        ()
    in
      post cfg "/v1/quote" body Types.Cross_chain.quote_response_of_yojson

  let build cfg ~quote_id ~recipient ?slippage_bps ?deadline_secs () =
    post
      cfg
      "/v1/build"
      (Body.build ~quote_id ~recipient ?slippage_bps ?deadline_secs ())
      Types.Cross_chain.build_of_yojson

  let transfers cfg ~wallet ?limit ?cursor () =
    let query =
      ("wallet", wallet) :: (opt "limit" Int.to_string limit @ opt "cursor" Fn.id cursor)
    in
      get cfg ~query "/v1/bridge/transfers" Types.Bridge.transfers_page_of_yojson

  let transfer cfg ~id =
    (* Encode everything, so an ID can never reach another endpoint. *)
    let segment = Uri.pct_encode ~component:(`Custom (`Path, "", "/")) id in
      get cfg ("/v1/bridge/transfers/" ^ segment) Types.Bridge.transfer_of_yojson

  let health cfg = get cfg "/v1/bridge/health" Types.Bridge.health_of_yojson
end

(* ============================================================ *)
(* Bundles *)
(* ============================================================ *)

module Multi = struct
  let quote cfg ~hub ~sells ?(buys = []) ?slippage_bps ?venue_filter () =
    let body =
      Body.multi_quote
        ~chain_id:(chain_id cfg)
        ~hub
        ~sells
        ~buys
        ?slippage_bps
        ?venue_filter
        ()
    in
      post cfg "/v1/multi/quote" body Types.Multi.quote_of_yojson

  let build cfg ~multi_quote_id ~recipient ~pull ?taker ?deadline_secs () =
    post
      cfg
      "/v1/multi/build"
      (Body.multi_build ~multi_quote_id ~recipient ~pull ?taker ?deadline_secs ())
      Types.Multi.build_of_yojson

  let corridors cfg ~to_chain_id =
    let query =
      [ ("fromChainId", Int.to_string (chain_id cfg))
      ; ("toChainId", Int.to_string to_chain_id) ]
    in
      get cfg ~query "/v1/multi/xcorridors" Types.Multi.corridors_of_yojson

  let cross_quote cfg ~to_chain_id ~corridor ~amount ~buys ~recipient ?slippage_bps () =
    let body =
      Body.multi_cross_quote
        ~from_chain_id:(chain_id cfg)
        ~to_chain_id
        ~corridor
        ~amount
        ~buys
        ~recipient
        ?slippage_bps
        ()
    in
      post cfg "/v1/multi/xquote" body Types.Multi.cross_quote_of_yojson

  let cross_build cfg ~multi_quote_id ~recipient ?source_quote_id () =
    post
      cfg
      "/v1/multi/xbuild"
      (Body.multi_cross_build ~multi_quote_id ~recipient ?source_quote_id ())
      Types.Multi.cross_build_of_yojson
end

(* ============================================================ *)
(* Stablecoins and real-world assets *)
(* ============================================================ *)

let idempotency_headers key =
  opt "Idempotency-Key" Idempotency_key.to_string key

module Stablecoins = struct
  let coins cfg ?chain_id () =
    get
      cfg
      ~query:(opt "chainId" Int.to_string chain_id)
      "/v1/stablecoins/coins"
      Types.Stablecoin.coins_of_yojson

  let quote
    cfg
    ~token_in
    ~token_out
    ~sell
    ?decimals
    ?slippage_bps
    ?integrator
    ?max_par_deviation_bps
    ?allow_off_peg
    ()
    =
    let body =
      Body.stablecoin
        ~chain_id:(chain_id cfg)
        ~token_in
        ~token_out
        ~sell
        ?decimals
        ?slippage_bps
        ?integrator
        ?max_par_deviation_bps
        ?allow_off_peg
        ()
    in
      post cfg "/v1/stablecoins/quote" body Types.Stablecoin.quote_response_of_yojson

  let swap
    cfg
    ~token_in
    ~token_out
    ~sell
    ~taker
    ?decimals
    ?slippage_bps
    ?deadline_secs
    ?integrator
    ?max_par_deviation_bps
    ?allow_off_peg
    ?idempotency_key
    ()
    =
    let body =
      Body.stablecoin
        ~chain_id:(chain_id cfg)
        ~token_in
        ~token_out
        ~sell
        ~taker
        ?decimals
        ?slippage_bps
        ?deadline_secs
        ?integrator
        ?max_par_deviation_bps
        ?allow_off_peg
        ()
    in
      post
        cfg
        ~headers:(idempotency_headers idempotency_key)
        "/v1/stablecoins/swap"
        body
        Types.Stablecoin.swap_response_of_yojson
end

module Rwa = struct
  let assets cfg ?chain_id ?category () =
    let query = opt "chainId" Int.to_string chain_id @ opt "category" Fn.id category in
      get cfg ~query "/v1/rwa/assets" Types.Rwa.assets_of_yojson

  let quote
    cfg
    ~token_in
    ~token_out
    ~sell
    ?decimals
    ?slippage_bps
    ?integrator
    ?max_ref_deviation_bps
    ?allow_off_reference
    ?allow_unreferenced
    ()
    =
    let body =
      Body.rwa
        ~chain_id:(chain_id cfg)
        ~token_in
        ~token_out
        ~sell
        ?decimals
        ?slippage_bps
        ?integrator
        ?max_ref_deviation_bps
        ?allow_off_reference
        ?allow_unreferenced
        ()
    in
      post cfg "/v1/rwa/quote" body Types.Rwa.quote_response_of_yojson

  let swap
    cfg
    ~token_in
    ~token_out
    ~sell
    ~taker
    ?decimals
    ?slippage_bps
    ?deadline_secs
    ?integrator
    ?max_ref_deviation_bps
    ?allow_off_reference
    ?allow_unreferenced
    ?idempotency_key
    ()
    =
    let body =
      Body.rwa
        ~chain_id:(chain_id cfg)
        ~token_in
        ~token_out
        ~sell
        ~taker
        ?decimals
        ?slippage_bps
        ?deadline_secs
        ?integrator
        ?max_ref_deviation_bps
        ?allow_off_reference
        ?allow_unreferenced
        ()
    in
      post
        cfg
        ~headers:(idempotency_headers idempotency_key)
        "/v1/rwa/swap"
        body
        Types.Rwa.swap_response_of_yojson
end

(* ============================================================ *)
(* Swap history *)
(* ============================================================ *)

module Swap_history = struct
  let page cfg ~address ?chain_id ?limit ?cursor () =
    let query =
      ("address", address)
      :: (opt "chainId" Int.to_string chain_id
          @ opt "limit" Int.to_string limit
          @ opt "cursor" Fn.id cursor)
    in
      get cfg ~query "/v1/swaps" Types.Swap_history.page_of_yojson

  let health cfg = get cfg "/v1/swaps/health" Types.Swap_history.health_of_yojson
end
