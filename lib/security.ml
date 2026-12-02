module Argon = Argon2.ID
module Curve = Mirage_crypto_ec.Ed25519

type data = { t : int; m : int; parallelism : int; salt : string }

let private_key_of ~data password =
  let res =
    Argon.hash_raw ~t_cost:data.t ~m_cost:data.m ~parallelism:data.parallelism
      ~pwd:password ~salt:data.salt ~hash_len:32
  in
  match res with
  | Ok raw -> Argon.hash_to_string raw |> Curve.priv_of_octets
  | Error e -> failwith @@ Argon2.ErrorCodes.message e

let public_key_of = Mirage_crypto_ec.Ed25519.pub_of_priv

let keys_of ~data password =
  Result.bind (private_key_of ~data password) (fun key ->
      Ok (public_key_of key, key))

let sign = Curve.sign
let verify = Curve.verify
