(* Check counters and fixtures shared by the LCX Liberty tests.

   Fixtures are live responses captured from swap-api.lcx.com, with long lists
   trimmed, calldata cut short and the wallet replaced by 0x1111... *)

open Core

let tests_run = ref 0
let tests_passed = ref 0
let tests_failed = ref 0

let check cond msg =
  incr tests_run;
  match cond with
  | true ->
    incr tests_passed;
    printf "  ✓ %s\n" msg
  | false ->
    incr tests_failed;
    printf "  ✗ FAIL: %s\n" msg

let check_float ?(tolerance = 1e-6) expected actual msg =
  check
    Float.(abs (expected - actual) <= tolerance)
    (sprintf "%s (expected %.8f, got %.8f)" msg expected actual)

let check_string ~expected actual msg =
  check
    (String.equal expected actual)
    (match String.equal expected actual with
     | true -> msg
     | false -> sprintf "%s (expected %S, got %S)" msg expected actual)

(** Run [f] on a success, or fail the check with the error. *)
let with_ok ~msg ~to_string result ~f =
  match result with
  | Ok value -> f value
  | Error e -> check false (sprintf "%s: %s" msg (to_string e))

let fixture name = In_channel.read_all (sprintf "fixtures/%s.json" name)

let summary () =
  printf "\n===========================================\n";
  printf "Total: %d  Passed: %d  Failed: %d\n" !tests_run !tests_passed !tests_failed;
  printf "===========================================\n";
  match !tests_failed with
  | 0 -> 0
  | _ -> 1
