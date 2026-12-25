(* LCX Liberty client and CLI against a server on localhost.

   Covers what decoding alone cannot: paths, headers, deadlines, paging and the
   exit codes of the command line. argv.(1) is cli_driver.exe. *)

open Core
open Async
open Support
module Cfg = Lcx_liberty.Cfg
module Rest = Lcx_liberty.Rest
module Adapter = Lcx_liberty.Fluxum_adapter.Adapter

type seen =
  { meth: string
  ; target: string (** path and query *)
  ; headers: Cohttp.Header.t
  ; body: string }

type reply =
  | Reply of int * (string * string) list * string
  | Hang

(** Serve [respond] for as long as [f] runs; [f] gets the base URL and a
    function listing the requests received so far. *)
let with_server respond ~f =
  let seen = Queue.create () in
  let%bind server =
    Cohttp_async.Server.create
      ~on_handler_error:`Ignore
      (Tcp.Where_to_listen.bind_to Localhost On_port_chosen_by_os)
      (fun ~body _address request ->
         let%bind body = Cohttp_async.Body.to_string body in
         let request =
           { meth= Cohttp.Code.string_of_method (Cohttp.Request.meth request)
           ; target= Cohttp.Request.resource request
           ; headers= Cohttp.Request.headers request
           ; body }
         in
           Queue.enqueue seen request;
           match respond request with
           | Hang -> Deferred.never ()
           | Reply (status, headers, body) ->
             Cohttp_async.Server.respond_string
               ~headers:(Cohttp.Header.of_list headers)
               ~status:(Cohttp.Code.status_of_code status)
               body)
  in
  let url = sprintf "http://localhost:%d" (Cohttp_async.Server.listening_on server) in
  let%bind result = f ~url ~seen:(fun () -> Queue.to_list seen) in
  let%map () = Cohttp_async.Server.close server in
    result

let json ?(status = 200) ?(headers = []) body = Reply (status, headers, body)
let cfg ?(api_key = "test-key") ?timeout ?(chain_id = 1) url =
  Cfg.of_chain_id ~api_url:url ~api_key ?timeout chain_id

let ok ~msg result =
  with_ok ~msg ~to_string:Rest.Error.to_string result ~f:(fun _ -> check true msg)

let test_requests () =
  printf "\n[Client] method, path, query and headers\n";
  let respond request =
    let path = List.hd_exn (String.split request.target ~on:'?') in
      json
        (fixture
           (match path with
            | "/v1/tokens" -> "tokens"
            | "/v1/quote" -> "quote_v4_split"
            | "/v1/allowance" -> "allowance"
            | "/v1/stablecoins/swap" -> "stablecoin_swap"
            | "/v1/price/history" -> "price_history"
            | "/health" -> "health"
            | _ -> "bridge_transfer"))
  in
    with_server respond ~f:(fun ~url ~seen ->
      let cfg = cfg url in
      let last () = List.last_exn (seen ()) in
      let%bind tokens = Rest.tokens cfg ~search:"a b&c" ~offset:60 ~limit:20 () in
        ok ~msg:"tokens" tokens;
        check_string
          ~expected:"/v1/tokens?chainId=1&search=a%20b%26c&offset=60&limit=20"
          (last ()).target
          "search text is escaped";
        check
          (Option.equal
             String.equal
             (Cohttp.Header.get (last ()).headers "authorization")
             (Some "Bearer test-key"))
          "the key goes in the Authorization header";
        let%bind quote =
          Rest.quote cfg ~token_in:"0xa" ~token_out:"0xb" ~sell:(Human "1") ()
        in
          ok ~msg:"quote" quote;
          check_string ~expected:"POST" (last ()).meth "a quote is a POST";
          check_string
            ~expected:{|{"chainId":1,"tokenIn":"0xa","tokenOut":"0xb","amount":"1"}|}
            (last ()).body
            "with a JSON body";
          let%bind allowance = Rest.allowance cfg ~token:"0xa" ~taker:"0xb" ~amount:"5" in
            ok ~msg:"allowance" allowance;
            check_string
              ~expected:"/v1/allowance?chainId=1&token=0xa&taker=0xb&amount=5"
              (last ()).target
              "allowance query";
            let%bind history =
              Rest.price_history cfg ~token:"0xa" ~day:(Date.of_string "2026-12-01")
            in
              ok ~msg:"price history" history;
              check_string
                ~expected:"/v1/price/history?chainId=1&token=0xa&day=2026-12-01"
                (last ()).target
                "price history query";
              let key = Rest.Idempotency_key.of_string "order-1" |> Result.ok_or_failwith in
              let%bind swap =
                Rest.Stablecoins.swap
                  cfg
                  ~token_in:"0xa"
                  ~token_out:"0xb"
                  ~sell:(Human "1")
                  ~taker:"0xc"
                  ~idempotency_key:key
                  ()
              in
                ok ~msg:"stablecoin swap" swap;
                check
                  (Option.equal
                     String.equal
                     (Cohttp.Header.get (last ()).headers "idempotency-key")
                     (Some "order-1"))
                  "the idempotency key is a header";
                let%bind transfer = Rest.Cross_chain.transfer cfg ~id:"../a?b/c" in
                  ok ~msg:"transfer" transfer;
                  check
                    (String.is_prefix (last ()).target ~prefix:"/v1/bridge/transfers/"
                     && not (String.is_substring (last ()).target ~substring:"?")
                     && String.count (last ()).target ~f:(Char.equal '/') = 4)
                    (sprintf "a transfer ID stays one path segment: %s" (last ()).target);
                  let%map health = Rest.health cfg in
                    ok ~msg:"health" health;
                    check
                      (Option.is_none
                         (Cohttp.Header.get (last ()).headers "authorization"))
                      "health sends no key")

let test_keys () =
  printf "\n[Client] keys\n";
  let respond _ = json ~status:401 (fixture "error_invalid_api_key") in
    with_server respond ~f:(fun ~url ~seen ->
      let%bind missing = Rest.chains (cfg ~api_key:" " url) in
        check
          (match missing with
           | Error `Missing_api_key -> true
           | Ok _ | Error _ -> false)
          "a blank key fails as Missing_api_key";
        check (List.is_empty (seen ())) "without sending anything";
        let%map refused = Rest.chains (cfg url) in
          check
            (match refused with
             | Error (`Unauthorized {code= "INVALID_API_KEY"; _}) -> true
             | Ok _ | Error _ -> false)
            "a refused key keeps LCX's code")

(* A server that sends its headers and part of a body, then nothing. *)
let test_stalled_body () =
  let hung_up = Ivar.create () in
  let%bind server =
    Tcp.Server.create
      ~on_handler_error:`Ignore
      (Tcp.Where_to_listen.bind_to Localhost On_port_chosen_by_os)
      (fun _address reader writer ->
         Writer.write writer "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n{";
         let%map (_ : string) = Reader.contents reader in
           Ivar.fill_if_empty hung_up ())
  in
  let url = sprintf "http://localhost:%d" (Tcp.Server.listening_on server) in
  let%bind result = Rest.chains (cfg ~timeout:(Time_ns.Span.of_int_ms 200) url) in
    check
      (match result with
       | Error (`Timeout _) -> true
       | Ok _ | Error _ -> false)
      "a body that stalls is a Timeout";
    let%bind closed =
      Clock_ns.with_timeout (Time_ns.Span.of_int_sec 2) (Ivar.read hung_up)
    in
      check
        (match closed with
         | `Result () -> true
         | `Timeout -> false)
        "and its connection is closed";
      Tcp.Server.close server

let test_failures () =
  printf "\n[Client] deadlines and transport\n";
  let%bind () =
    with_server
      (fun _ -> Hang)
      ~f:(fun ~url ~seen:_ ->
        let timeout = Time_ns.Span.of_int_ms 200 in
        let started = Time_ns.now () in
        let%map result = Rest.chains (cfg ~timeout url) in
          check
            (match result with
             | Error (`Timeout span) -> Time_ns.Span.equal span timeout
             | Ok _ | Error _ -> false)
            "a silent server is a Timeout";
          check
            Time_ns.(Span.(diff (now ()) started < of_int_sec 5))
            "reported at the deadline")
  in
  let%bind () = test_stalled_body () in
  let%bind () =
    with_server
      (fun _ ->
         json
           ~status:429
           ~headers:[("Retry-After", "7")]
           {|{"success": false, "code": "RATE_LIMITED", "message": "slow down"}|})
      ~f:(fun ~url ~seen:_ ->
        let%map result = Rest.chains (cfg url) in
          check
            (match result with
             | Error (`Api {retry_after= Some span; _}) ->
               Time_ns.Span.equal span (Time_ns.Span.of_int_sec 7)
             | Ok _ | Error _ -> false)
            "Retry-After is kept")
  in
  let%bind () =
    with_server
      (fun _ -> json ~status:503 {|{"ready": false, "chains": {}}|})
      ~f:(fun ~url ~seen:_ ->
        let%map result = Rest.ready (cfg url) in
          check
            (match result with
             | Ok {ready= false; _} -> true
             | Ok _ | Error _ -> false)
            "a 503 from /ready still says ready=false")
  in
  let%map refused = Rest.chains (cfg "http://localhost:1") in
    check
      (match refused with
       | Error (`Network _) -> true
       | Ok _ | Error _ -> false)
      "a refused connection is Network, not an exception"

(* 450 slots in pages of at most 200. Like LCX, it can leave out the rows of
   some slots ([dropped]) while offsets still count them. *)
let token_server ?(dropped = fun (_ : int) -> false) request =
  let query name =
    Uri.get_query_param (Uri.of_string request.target) name
    |> Option.value_map ~default:0 ~f:Int.of_string
  in
  let offset = query "offset" in
  let served = Int.min (query "limit") (450 - offset) in
  let tokens =
    List.init served ~f:(fun i -> offset + i)
    |> List.filter ~f:(fun slot -> not (dropped slot))
    |> List.map ~f:(sprintf {|{"address": "0x%d"}|})
    |> String.concat ~sep:","
  in
  let next = offset + served in
    json
      (sprintf
         {|{"success": true, "data": {"tokens": [%s], "offset": %d, "hasMore": %b, "nextOffset": %s}}|}
         tokens
         offset
         (next < 450)
         (match next < 450 with
          | true -> Int.to_string next
          | false -> "null"))

let every_25th slot = slot % 25 = 24

let test_paging () =
  printf "\n[Client] token pages\n";
  let%bind () =
    with_server (fun request -> token_server request) ~f:(fun ~url ~seen ->
      let%bind all = Rest.all_tokens (cfg url) () in
        with_ok ~msg:"all tokens" ~to_string:Rest.Error.to_string all ~f:(fun listing ->
          let addresses =
            List.map listing.tokens ~f:(fun (t : Rest.Types.token) -> t.address)
          in
            check
              (Option.is_none listing.next_offset
               && List.equal String.equal addresses (List.init 450 ~f:(sprintf "0x%d")))
              "every page, once and in order";
            check (List.length (seen ()) = 3) "in three requests");
        let%bind some = Rest.all_tokens (cfg url) ~max_tokens:250 () in
          with_ok ~msg:"some tokens" ~to_string:Rest.Error.to_string some ~f:(fun listing ->
            check
              (List.length listing.tokens = 250
               && Option.equal Int.equal listing.next_offset (Some 250))
              "max_tokens stops early and says so");
          let%map symbols =
            Adapter.get_symbols (Adapter.create ~cfg:(cfg url) ()) ()
          in
            with_ok ~msg:"symbols" ~to_string:Rest.Error.to_string symbols ~f:(fun tokens ->
              check (List.length tokens = 450) "get_symbols goes past the first page"))
  in
  let%bind () =
    with_server
      (token_server ~dropped:(fun slot -> slot = 10 || slot = 11))
      ~f:(fun ~url ~seen:_ ->
        (* slots 0 to 10 give 10 rows; the one-row page at slot 11 is empty *)
        let%map result = Rest.all_tokens (cfg url) ~max_tokens:11 () in
          with_ok ~msg:"gaps" ~to_string:Rest.Error.to_string result ~f:(fun listing ->
            check
              (List.length listing.tokens = 11
               && Option.equal Int.equal listing.next_offset (Some 13))
              "an empty page with more behind it does not end the listing"))
  in
  let limited = ref true in
  let flaky request =
    match !limited with
    | true ->
      limited := false;
      json ~status:429 {|{"success": false, "code": "RATE_LIMITED", "message": "wait"}|}
    | false -> token_server request
  in
    with_server flaky ~f:(fun ~url ~seen:_ ->
      let%map result = Rest.all_tokens (cfg url) ~max_tokens:10 () in
        with_ok ~msg:"retry" ~to_string:Rest.Error.to_string result ~f:(fun listing ->
          check (List.length listing.tokens = 10) "a rate-limited page is retried"))

let run_cli driver ?(api_key = "test-key") ~url args =
  let env =
    `Override [(Cfg.api_url_env_var, Some url); (Cfg.api_key_env_var, Some api_key)]
  in
  let%bind process = Process.create_exn ~env ~prog:driver ~args () in
  let%map output = Process.collect_output_and_wait process in
    (output.exit_status, output.stdout, output.stderr)

(* What the commands print, beyond the exit code. *)
let test_cli_output driver =
  printf "\n[CLI] output\n";
  let prints ~msg ~says ~respond args =
    with_server respond ~f:(fun ~url ~seen:_ ->
      let%map status, stdout, stderr = run_cli driver ~url args in
        check
          (Result.is_ok status
           && String.is_empty stderr
           && List.for_all says ~f:(fun substring -> String.is_substring stdout ~substring))
          msg)
  in
  let replies name _ = json (fixture name) in
  let%bind () =
    prints
      ["tokens"; "--all"; "192"]
      ~respond:(token_server ~dropped:every_25th)
      ~says:["more: --offset 199"]
      ~msg:"--all resumes from LCX's offset, not from the number of rows"
  in
  let build = ["--multi-quote-id"; "m"; "--recipient"; "0xc"] in
  let%bind () =
    prints
      (["multi"; "build"] @ build)
      ~respond:(replies "multi_build_allowance")
      ~says:["simulation: skipped ("]
      ~msg:"multi build says the dry run was skipped, and why"
  in
  let%bind () =
    prints
      (["multi"; "xbuild"] @ build)
      ~respond:(replies "multi_xbuild")
      ~says:["destination simulation: ok"]
      ~msg:"multi xbuild reports the destination dry run"
  in
    Deferred.List.iter
      ~how:`Sequential
      [ (["ready"], "ready")
      ; (["prices"; "--token"; "0xa"], "prices")
      ; (["stablecoin"; "coins"], "stablecoin_coins")
      ; (["bridge"; "health"], "bridge_health")
      ; (["bridge"; "transfers"; "--wallet"; "0xa"], "bridge_transfers") ]
      ~f:(fun (args, name) ->
        prints
          (args @ ["--json"])
          ~respond:(replies name)
          ~says:["{"]
          ~msg:(sprintf "%s --json" (String.concat ~sep:" " args)))

let test_cli driver =
  printf "\n[CLI] exit codes and streams\n";
  let run = run_cli driver in
  let failed = function
    | Error (`Exit_non_zero _) -> true
    | Ok () | Error (`Signal _) -> false
  in
  let quote = ["quote"; "--token-in"; "0xa"; "--token-out"; "0xb"] in
  let fails ?api_key ~url ~says ~msg args =
    let%map status, stdout, stderr = run ?api_key ~url args in
      check
        (failed status
         && String.is_empty stdout
         && String.is_substring stderr ~substring:says)
        (match failed status with
         | true -> msg
         | false -> sprintf "%s (exited 0)" msg)
  in
  let%bind () =
    with_server
      (fun _ -> json (fixture "quote_v4_split"))
      ~f:(fun ~url ~seen ->
        let%bind status, stdout, stderr = run ~url (quote @ ["--amount"; "1"]) in
          check
            (Result.is_ok status
             && String.is_empty stderr
             && String.is_substring stdout ~substring:"uniswap-v4:0x")
            "a quote prints to stdout and exits 0";
          let%bind status, stdout, _ = run ~url (quote @ ["--amount"; "1"; "--json"]) in
            check
              (Result.is_ok status
               && (match Yojson.Safe.from_string stdout with
                   | json -> Result.is_ok (Rest.Types.quote_of_yojson json)
                   | exception Yojson.Json_error _ -> false))
              "--json prints JSON that decodes again";
            let sent = List.length (seen ()) in
            let%bind () =
              fails ~url quote ~says:"--amount" ~msg:"no amount is a usage error"
            in
            let%bind () =
              fails
                ~url
                (quote @ ["--amount"; "1"; "--amount-in"; "1"])
                ~says:"--amount"
                ~msg:"two amounts are a usage error"
            in
            let%bind () =
              fails
                ~url
                (quote
                 @ ["--amount"; "1"; "--include-venues"; "a"; "--exclude-venues"; "b"])
                ~says:"venues"
                ~msg:"both venue filters are a usage error"
            in
            let%bind () =
              fails
                ~url
                ["multi"; "quote"; "--hub"; "0xh"; "--sell"; "0xa"]
                ~says:"ADDR=UNITS"
                ~msg:"a malformed --sell is a usage error"
            in
            let%map () =
              fails
                ~url
                ~api_key:""
                (quote @ ["--amount"; "1"])
                ~says:"LCX_API_KEY"
                ~msg:"an empty LCX_API_KEY fails and names the variable"
            in
              check (List.length (seen ()) = sent) "none of these reached the server")
  in
  let%bind () =
    with_server
      (fun _ -> json ~status:401 (fixture "error_invalid_api_key"))
      ~f:(fun ~url ~seen:_ ->
        Deferred.List.iter
          ~how:`Sequential
          [ quote @ ["--amount"; "1"]
          ; ["chains"]
          ; ["multi"; "corridors"; "--to-chain-id"; "8453"]
          ; ["rwa"; "assets"] ]
          ~f:(fun args ->
            fails
              ~url
              args
              ~says:
                (match args with
                 | "multi" :: _ -> "multi corridors failed: INVALID_API_KEY"
                 | _ -> "INVALID_API_KEY")
              ~msg:(sprintf "%s: an API error exits non-zero" (List.hd_exn args))))
  in
    with_server
      (fun _ -> json ~status:422 (fixture "error_insufficient_liquidity"))
      ~f:(fun ~url ~seen:_ ->
        fails
          ~url
          (quote @ ["--amount"; "1"])
          ~says:"insufficient_liquidity"
          ~msg:"a refused quote exits non-zero with LCX's code")

let () =
  let driver = (Sys.get_argv ()).(1) in
    don't_wait_for
      (let%bind () = test_requests () in
       let%bind () = test_keys () in
       let%bind () = test_failures () in
       let%bind () = test_paging () in
       let%bind () = test_cli driver in
       let%bind () = test_cli_output driver in
         exit (summary ()));
    never_returns (Scheduler.go ())
