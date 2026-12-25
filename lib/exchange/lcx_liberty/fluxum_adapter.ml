(** LCX Liberty DEX Adapter

    Partial implementation of Exchange_intf.S for the LCX Liberty DEX
    aggregator.

    {b Status:} MARKET DATA ONLY (read-only quote path)

    {b Features:}
    - ✅ Quotes: priced route with pool split, block number, min output
    - ✅ Calldata: [Rest.swap] returns the unsigned transaction as data
    - ✅ The rest of the developer API, through [Rest]: approvals, prices,
      cross-chain routes, bundles, stablecoins, real-world assets, history
    - ✅ Ticker and two-sided synthetic book from quotes
    - ✅ Token list and served chains
    - ❌ Trading operations (signing and broadcasting are not implemented)

    {b Architecture:}
    - One API key across the EVM chains LCX indexes (see [Rest.Chains])
    - Quotes are pinned to a block and expire after 120 seconds
    - The minimum output is enforced on chain by LCX's router

    {b Authentication:}
    - Every endpoint except [/health] and [/ready] needs a key, sent as
      [Authorization: Bearer <key>]
    - Set it in the [LCX_API_KEY] environment variable

    {b Symbol Format:}
    - ["0xBase-0xQuote"] token addresses on the configured chain
    - Ethereum shortcuts: ["ETH-USDC"], ["ETH-USDT"], ["WETH-USDC"], ["WBTC-USDC"]
    - The zero address is the chain's native asset

    @see <https://dex.lcx.com/docs> LCX Liberty DEX API documentation *)

open Core
open Async
module Types = Fluxum.Types
module Exchange_intf = Fluxum.Exchange_intf

module Adapter = struct
  type t =
    { cfg: (module Cfg.S)
    ; max_symbols: int }

  (** [max_symbols] bounds {!get_symbols}: LCX indexes over 100,000 tokens on
      Ethereum alone, 200 to a page. *)
  let create ~cfg ?(max_symbols = Rest.default_max_tokens) () = {cfg; max_symbols}

  module Venue = struct
    let t = Types.Venue.Lcx_liberty
  end

  module Native = struct
    module Order = struct
      type id = string (* Transaction hash *)
      type request = unit
      type response = Rest.Types.swap
      type status = unit
    end

    module Trade = struct
      type t = unit (* Fills are on-chain *)
    end

    module Balance = struct
      type t = unit (* Balances are on-chain, use RPC *)
    end

    module Book = struct
      type update = unit

      (** (sell base for quote, sell that output back for base) *)
      type snapshot = Rest.Types.quote * Rest.Types.quote
    end

    module Ticker = struct
      type t = Rest.Types.quote
    end

    module Public_trade = struct
      type t = unit
    end

    module Candle = struct
      type t = unit
    end

    module Symbol_info = struct
      type t = Rest.Types.token
    end

    module Error = struct
      type t = Rest.Error.t
    end

    module Deposit_address = struct
      type t = unit
    end

    module Deposit = struct
      type t = unit
    end

    module Withdrawal = struct
      type t = unit
    end
  end

  let unsupported msg = Deferred.return (Error (`Api_error msg : Rest.Error.t))

  (* Trading and account operations: on-chain, out of scope *)
  let place_order (_ : t) (_ : Native.Order.request) =
    unsupported "LCX Liberty swaps are signed and sent by the caller's wallet"

  let cancel_order (_ : t) (_ : Native.Order.id) =
    unsupported "LCX Liberty swaps are atomic, nothing to cancel"

  let balances (_ : t) = unsupported "Balances are on-chain, use an EVM RPC"

  let get_order_status (_ : t) (_ : Native.Order.id) =
    unsupported "Track the transaction hash with an EVM RPC"

  let get_open_orders (_ : t) ?symbol:_ () =
    unsupported "LCX Liberty is a DEX aggregator, no resting orders"

  let get_order_history (_ : t) ?symbol:_ ?limit:_ () =
    unsupported "Order history is on-chain"

  let get_my_trades (_ : t) ~symbol:_ ?limit:_ () = unsupported "Trade history is on-chain"

  let cancel_all_orders (_ : t) ?symbol:_ () =
    unsupported "LCX Liberty swaps are atomic, nothing to cancel"

  let get_candles (_ : t) ~symbol:_ ~timeframe:_ ?since:_ ?until:_ ?limit:_ () =
    unsupported "LCX Liberty does not serve candles"

  let get_deposit_address (_ : t) ~currency:_ ?network:_ () =
    unsupported "Use the wallet address for deposits"

  let withdraw (_ : t) ~currency:_ ~amount:_ ~address:_ ?tag:_ ?network:_ () =
    unsupported "Transfers are made from the wallet"

  let get_deposits (_ : t) ?currency:_ ?limit:_ () = unsupported "Use a block explorer"
  let get_withdrawals (_ : t) ?currency:_ ?limit:_ () = unsupported "Use a block explorer"

  let get_recent_trades (_ : t) ~symbol:_ ?limit:_ () =
    unsupported "Recent trades are on-chain"

  (* ---------------------------------------------------------- *)
  (* Market data *)
  (* ---------------------------------------------------------- *)

  (** Resolve ["BASE-QUOTE"] to token addresses on the configured chain. *)
  let pair_of_symbol ~chain_id symbol : (string * string, string) Result.t =
    let shortcut = function
      | "ETH" -> Some Rest.Tokens.native
      | "WETH" -> Some Rest.Tokens.weth
      | "USDC" -> Some Rest.Tokens.usdc
      | "USDT" -> Some Rest.Tokens.usdt
      | "WBTC" -> Some Rest.Tokens.wbtc
      | _ -> None
    in
    let resolve leg =
      match String.is_prefix leg ~prefix:"0x", chain_id with
      | true, _ -> Ok leg
      | false, 1 ->
        shortcut (String.uppercase leg)
        |> Result.of_option ~error:(sprintf "unknown token %S, use its 0x address" leg)
      | false, _ ->
        Error (sprintf "token %S: use 0x addresses on chain %d" leg chain_id)
    in
      match String.lsplit2 symbol ~on:'-' with
      | None -> Error (sprintf "symbol %S must be BASE-QUOTE" symbol)
      | Some (base, quote) ->
        let open Result.Let_syntax in
        let%bind base = resolve base in
        let%map quote = resolve quote in
          (base, quote)

  let with_pair (t : t) symbol ~f =
    let (module Cfg) = t.cfg in
      match pair_of_symbol ~chain_id:Cfg.chain_id symbol with
      | Error msg -> unsupported msg
      | Ok pair -> f pair

  (** The deepest tokens first, page by page up to [max_symbols]. *)
  let get_symbols (t : t) () =
    Rest.all_tokens t.cfg ~max_tokens:t.max_symbols ()
    >>| Result.map ~f:(fun (listing : Rest.Token_listing.t) ->
      (match listing.next_offset with
       | None -> ()
       | Some _ ->
         Log.Global.info
           "LCX Liberty: listed the first %d tokens, more are indexed"
           (List.length listing.tokens));
      listing.tokens)

  (** Quote for one human unit of the base token. *)
  let get_ticker (t : t) ~symbol () =
    with_pair t symbol ~f:(fun (base, quote) ->
      Rest.quote t.cfg ~token_in:base ~token_out:quote ~sell:(Rest.Sell.Human "1") ())

  let get_order_book (t : t) ~symbol ?limit:_ () =
    with_pair t symbol ~f:(fun (base_token, quote_token) ->
      Rest.order_book t.cfg ~base_token ~quote_token ~amount:"1")

  module Streams = struct
    let trades (_ : t) =
      let r, _w = Pipe.create () in
        Deferred.return r

    let book_updates (_ : t) =
      let r, _w = Pipe.create () in
        Deferred.return r
  end

  module Normalize = struct
    let not_tracked = "LCX Liberty is a DEX aggregator - use quote/swap, not order tracking"

    let order_response (_ : Native.Order.response) : (Types.Order.t, string) Result.t =
      Error not_tracked

    let order_status (_ : Native.Order.status) : Types.Order_status.t =
      Types.Order_status.Rejected not_tracked

    let order_from_status (_ : Native.Order.status) : (Types.Order.t, string) Result.t =
      Error not_tracked

    let trade (_ : Native.Trade.t) : (Types.Trade.t, string) Result.t = Error not_tracked

    let balance (_ : Native.Balance.t) : (Types.Balance.t, string) Result.t =
      Error "LCX Liberty balances are on-chain"

    let book_update (() : Native.Book.update) : Types.Book_update.t =
      { venue= Venue.t
      ; symbol= ""
      ; side= Types.Book_update.Side.Bid
      ; levels= []
      ; ts= None
      ; is_snapshot= true }

    let symbol_info (token : Native.Symbol_info.t) : Types.Symbol_info.t =
      { venue= Venue.t
      ; symbol= token.address
      ; base_currency= Option.value token.symbol ~default:token.address
      ; quote_currency= ""
      ; status=
          (match token.listed with
           | Some true -> "listed"
           | Some false | None -> "indexed")
      ; min_order_size= 0.
      ; tick_size= None
      ; quote_increment= None }

    (** ["IN-OUT"]. The native coin goes by its own symbol: its hops say WETH
        because pools hold the wrapped token, but the quote trades ETH. Other
        tokens take their hop symbol, or their address without one. *)
    let pair_symbol (q : Rest.Types.quote) =
      let label ~token ~hop_symbol =
        let native_symbol =
          match String.equal token Rest.Tokens.native with
          | true -> Rest.Chains.native_symbol q.chainId
          | false -> None
        in
          Option.first_some native_symbol hop_symbol |> Option.value ~default:token
      in
      let hops = List.concat_map q.routes ~f:(fun (r : Rest.Types.route) -> r.hops) in
      let first_in = Option.bind (List.hd hops) ~f:(fun hop -> hop.tokenInSymbol) in
      let last_out = Option.bind (List.last hops) ~f:(fun hop -> hop.tokenOutSymbol) in
        sprintf
          "%s-%s"
          (label ~token:q.input.token ~hop_symbol:first_in)
          (label ~token:q.output.token ~hop_symbol:last_out)

    let ticker (q : Native.Ticker.t) : (Types.Ticker.t, string) Result.t =
      let open Result.Let_syntax in
      let%map price = Rest.Types.price q in
        ({ venue= Venue.t
         ; symbol= pair_symbol q
         ; last_price= price
         ; bid_price= price
         ; ask_price= price
         ; high_24h= 0.
         ; low_24h= 0.
         ; volume_24h= 0.
         ; quote_volume= None
         ; price_change= None
         ; price_change_pct= None
         ; ts= Some (Time_float_unix.of_span_since_epoch (Time_float_unix.Span.of_int_sec q.createdAt)) }
         : Types.Ticker.t)

    (** Bid: what selling the base fetches. Ask: base bought back with that
        output, inverted. Volumes are the base amounts of each leg. *)
    let order_book ((sell_q, buy_q) : Native.Book.snapshot)
      : (Types.Order_book.t, string) Result.t
      =
      let open Result.Let_syntax in
      let%bind bid_price = Rest.Types.price sell_q in
      let%bind buy_rate = Rest.Types.price buy_q in
      let%bind base_dec =
        Result.of_option sell_q.input.decimals ~error:"base token decimals unknown"
      in
      let%bind bid_volume = Rest.Types.scale ~decimals:base_dec sell_q.input.amount in
      let%bind ask_volume = Rest.Types.scale ~decimals:base_dec buy_q.output.amount in
      let bid = {Types.Order_book.Price_level.price= bid_price; volume= bid_volume} in
      let ask = {Types.Order_book.Price_level.price= 1. /. buy_rate; volume= ask_volume} in
        Ok
          ({ venue= Venue.t
           ; symbol= pair_symbol sell_q
           ; bids= [bid]
           ; asks= [ask]
           ; ts= None
           ; epoch= sell_q.blockNumber }
           : Types.Order_book.t)

    let public_trade (_ : Native.Public_trade.t) : (Types.Public_trade.t, string) Result.t =
      Error "LCX Liberty does not serve public trades"

    let candle (_ : Native.Candle.t) : (Types.Candle.t, string) Result.t =
      Error "LCX Liberty does not serve candles"

    let deposit_address (_ : Native.Deposit_address.t)
      : (Types.Deposit_address.t, string) Result.t
      =
      Error "LCX Liberty is an EVM DEX - use the wallet address"

    let deposit (_ : Native.Deposit.t) : (Types.Deposit.t, string) Result.t =
      Error "LCX Liberty is an EVM DEX - use a block explorer"

    let withdrawal (_ : Native.Withdrawal.t) : (Types.Withdrawal.t, string) Result.t =
      Error "LCX Liberty is an EVM DEX - use a block explorer"

    let error (e : Native.Error.t) : Types.Error.t =
      let specific code =
        Types.Error.Exchange_specific
          {venue= Venue.t; code; message= Rest.Error.to_string e}
      in
        match e with
        | `Missing_api_key | `Unauthorized _ -> Types.Error.Auth_failed
        | `Network exn -> Types.Error.Transport exn
        | `Api api when Rest.Error.Api.is_rate_limited api -> Types.Error.Rate_limited
        | `Api {code; message; _} ->
          Types.Error.Exchange_specific {venue= Venue.t; code; message}
        | `Http (status, _) -> specific (Int.to_string status)
        | `Timeout _ -> specific "timeout"
        | `Json_parse _ -> specific "json"
        | `Api_error _ -> specific "api"
  end
end

(* Checked here so a drift from the interface fails the build, not a caller. *)
module _ : Exchange_intf.S = Adapter

module Builder = struct
  module E = Adapter

  let make_order_request ~symbol:_ ~side:_ ~kind:_ ~qty:_ = ()
end
