(** LCX Liberty DEX

    EVM DEX aggregator by LCX. One [POST /v1/quote] returns a priced route
    split across pools and pinned to a block; [POST /v1/swap] adds the
    unsigned calldata. The router enforces the minimum output on chain.

    This binding covers LCX's developer API but never touches a wallet: swap
    and build calls return unsigned transactions as data. [POST /v1/submit],
    which broadcasts a signed one, is left out on purpose.

    API Key:
    - Required for every endpoint except [/health] and [/ready] (free tier
      available from LCX)
    - Set via the LCX_API_KEY environment variable

    @see <https://dex.lcx.com/docs> *)

open Core
module Cfg = Cfg
module Rest = Rest
module Fluxum_adapter = Fluxum_adapter

(** Human-readable summary of a quote: amounts, floor, block, split. *)
val describe_quote : Rest.Types.quote -> string

(** [fluxum lcx-liberty ...] *)
val command : Command.t
