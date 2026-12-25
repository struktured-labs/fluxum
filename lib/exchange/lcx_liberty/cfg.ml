open Core

module type S = sig
  val api_url : string
  val api_key : string option
  val chain_id : int
  val timeout : Time_ns.Span.t
end

let default_api_url = "https://swap-api.lcx.com"
let default_timeout = Time_ns.Span.of_int_sec 20
let api_key_env_var = "LCX_API_KEY"
let api_url_env_var = "LCX_API_URL"

let non_blank value =
  match String.strip value with
  | "" -> None
  | stripped -> Some stripped

let env name = Option.bind (Sys.getenv name) ~f:non_blank
let api_key () = env api_key_env_var

let of_chain_id ?api_url ?api_key:key ?(timeout = default_timeout) chain_id =
  let api_url =
    Option.first_some api_url (env api_url_env_var) |> Option.value ~default:default_api_url
  in
  let api_key = Option.value_map key ~default:(api_key ()) ~f:non_blank in
    (module struct
      let api_url = api_url
      let api_key = api_key
      let chain_id = chain_id
      let timeout = timeout
    end : S)

module Ethereum = (val of_chain_id 1)
module Base = (val of_chain_id 8453)
module Arbitrum = (val of_chain_id 42161)
module Optimism = (val of_chain_id 10)
module Polygon = (val of_chain_id 137)
module Bsc = (val of_chain_id 56)
module Avalanche = (val of_chain_id 43114)

let or_default cfg_opt = Option.value cfg_opt ~default:(module Ethereum : S)
