(** LCX Liberty DEX configuration

    One API key works across every chain the aggregator indexes, so a config
    is the shared base URL and key plus the chain to quote on.

    The key is read from the [LCX_API_KEY] environment variable. It is never
    hard-coded; get a free one from LCX's dashboard. *)

open Core

module type S = sig
  (** Base URL of the developer API, without the [/v1] prefix. *)
  val api_url : string

  (** Bearer API key. [None] when unset or blank: calls that need a key then
      fail locally instead of sending an empty bearer token. *)
  val api_key : string option

  (** EVM chain ID the adapter quotes on (1=Ethereum, 8453=Base, ...). *)
  val chain_id : int

  (** Deadline for one request, from connecting to the last body byte. *)
  val timeout : Time_ns.Span.t
end

(** [https://swap-api.lcx.com] *)
val default_api_url : string

(** 20 seconds, as in LCX's own SDK. *)
val default_timeout : Time_ns.Span.t

(** ["LCX_API_KEY"] *)
val api_key_env_var : string

(** ["LCX_API_URL"]: overrides the base URL, for a proxy or a test server. *)
val api_url_env_var : string

(** Create a config for any chain ID that [/v1/chains] lists. An explicit
    [api_key] or [api_url] wins over its environment variable; a blank key is
    no key. *)
val of_chain_id
  :  ?api_url:string
  -> ?api_key:string
  -> ?timeout:Time_ns.Span.t
  -> int
  -> (module S)

module Ethereum : S
module Base : S
module Arbitrum : S
module Optimism : S
module Polygon : S
module Bsc : S
module Avalanche : S

(** Ethereum when [None]. *)
val or_default : (module S) option -> (module S)
