(** Tests for Rate_limiter's error classification and retry behaviour. *)

open Async
module Rate_limiter = Exchange_common.Rate_limiter

let fast_config =
  { Rate_limiter.requests_per_second= 1000.0
  ; burst_size= 100
  ; initial_backoff_sec= 0.001
  ; max_backoff_sec= 0.01
  ; backoff_multiplier= 2.0 }

(** Run [with_rate_limit_retry] against a function that fails with [err] on
    its first [failures] calls, then succeeds. Returns the result and the
    number of calls made. *)
let run_retry ~is_rate_limited ~failures err =
  let calls = ref 0 in
  let limiter = Rate_limiter.create ~config:fast_config () in
  let result =
    Thread_safe.block_on_async_exn (fun () ->
      Rate_limiter.with_rate_limit_retry ~max_retries:3 limiter ~is_rate_limited
        ~f:(fun () ->
          incr calls;
          match !calls <= failures with
          | true -> return (Error err)
          | false -> return (Ok ())))
  in
    result, !calls

let too_many_requests = function
  | `Too_many_requests (_ : string) -> true
  | _ -> false

let normalized_rate_limited = function
  | `Rate_limited -> true
  | _ -> false

let%test "`Too_many_requests is retried until success" =
  let result, calls =
    run_retry ~is_rate_limited:too_many_requests ~failures:2
      (`Too_many_requests "slow down")
  in
    Result.is_ok result && calls = 3

(* The old Obj.magic check missed constant constructors such as `Rate_limited. *)
let%test "`Rate_limited (constant constructor) is retried until success" =
  let result, calls =
    run_retry ~is_rate_limited:normalized_rate_limited ~failures:2 `Rate_limited
  in
    Result.is_ok result && calls = 3

let%test "HTTP 429 is retried when the venue classifies it" =
  let result, calls =
    run_retry
      ~is_rate_limited:(function
        | `Http (429, (_ : string)) -> true
        | _ -> false)
      ~failures:1
      (`Http (429, "rate limited"))
  in
    Result.is_ok result && calls = 2

let%test "non-rate-limit errors are returned without retry" =
  let result, calls =
    run_retry ~is_rate_limited:too_many_requests ~failures:5 (`Bad_request "nope")
  in
    (match result with
     | Error (`Bad_request _) -> true
     | Error (`Too_many_requests _) | Ok () -> false)
    && calls = 1

let%test "retries stop after max_retries and return the rate-limit error" =
  let result, calls =
    run_retry ~is_rate_limited:normalized_rate_limited ~failures:100 `Rate_limited
  in
    (match result with
     | Error `Rate_limited -> true
     | Ok () -> false)
    && calls = 4

let%test "with_rate_limit enters backoff on a classified rate-limit error" =
  let limiter = Rate_limiter.create ~config:fast_config () in
  let (_ : (unit, _) Result.t) =
    Thread_safe.block_on_async_exn (fun () ->
      Rate_limiter.with_rate_limit limiter ~is_rate_limited:normalized_rate_limited
        ~f:(fun () -> return (Error `Rate_limited)))
  in
    limiter.in_backoff

let%test "with_rate_limit does not back off on other errors" =
  let limiter = Rate_limiter.create ~config:fast_config () in
  let (_ : (unit, _) Result.t) =
    Thread_safe.block_on_async_exn (fun () ->
      Rate_limiter.with_rate_limit limiter ~is_rate_limited:normalized_rate_limited
        ~f:(fun () -> return (Error `Not_found)))
  in
    not limiter.in_backoff
