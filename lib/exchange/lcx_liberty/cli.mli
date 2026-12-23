(** The [lcx-liberty] command line.

    Every subcommand prints text, or the decoded response with [--json]. A
    failed call prints LCX's code and message to stderr and exits 1. *)

open Core

(** Amounts, floor, block, spender and pool split of a quote. *)
val describe_quote : Rest.Types.quote -> string

val command : Command.t
