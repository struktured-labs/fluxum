(** LCX Liberty DEX configuration

    One API key works across every chain the aggregator indexes, so a config
    is the shared base URL and key plus the chain to quote on.

    The key is read from the [LCX_API_KEY] environment variable. It is never
    hard-coded; get a free one from LCX's dashboard. *)

open Core

module type S = sig
  (** Base URL of the developer API, without the [/v1] prefix. *)
  val api_url : string

  (** Bearer API key. Every call is refused with 401 without one. *)
  val api_key : string option

  (** EVM chain ID the adapter quotes on (1=Ethereum, 8453=Base, ...). *)
  val chain_id : int
end

let default_api_url = "https://swap-api.lcx.com"
let api_key_env_var = "LCX_API_KEY"
let api_key () = Sys.getenv api_key_env_var

(** Create a config for any chain ID that [/v1/chains] lists. *)
let of_chain_id ?(api_url = default_api_url) ?api_key:key chain_id =
  let key =
    match key with
    | Some _ -> key
    | None -> api_key ()
  in
    (module struct
      let api_url = api_url
      let api_key = key
      let chain_id = chain_id
    end : S)

(** Ethereum Mainnet *)
module Ethereum = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 1
end

(** Base *)
module Base = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 8453
end

(** Arbitrum One *)
module Arbitrum = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 42161
end

(** Optimism *)
module Optimism = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 10
end

(** Polygon *)
module Polygon = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 137
end

(** BNB Smart Chain *)
module Bsc = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 56
end

(** Avalanche C-Chain *)
module Avalanche = struct
  let api_url = default_api_url
  let api_key = api_key ()
  let chain_id = 43114
end

let or_default cfg_opt = Option.value cfg_opt ~default:(module Ethereum : S)
