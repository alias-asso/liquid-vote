module Derive = Argon2.ID
module Curve = Mirage_crypto_ec.Ed25519
module Hash = Digestif.SHA3_256

type data = { t : int; m : int; parallelism : int; salt : string }

(** `private_key_of` derives the private key from `password` using `data`.
    `data.salt` is never used. *)
let private_key_of ~data password =
  let res =
    Derive.hash_raw ~t_cost:data.t ~m_cost:data.m ~parallelism:data.parallelism
      ~pwd:password
      ~salt:(Hash.digest_string password |> Hash.to_raw_string)
      ~hash_len:32
  in
  match res with
  | Ok raw -> Derive.hash_to_string raw |> Curve.priv_of_octets
  | Error e -> failwith @@ Argon2.ErrorCodes.message e

let public_key_of = Curve.pub_of_priv

(** `keys_of` returns the public key and the private key derivated from the
    password. See `private_key_of` and `public_key_of`.*)
let keys_of ~data password =
  Result.bind (private_key_of ~data password) (fun key ->
      Ok (public_key_of key, key))

let sign = Curve.sign
let verify = Curve.verify
let verify_hash pwd (hash : Derive.encoded) = Derive.verify ~encoded:hash ~pwd

(** `generate_hash data pwd` creates a new hash of `pwd` using `data`.
    `data.salt` is not used if it is empty. *)
let generate_hash ~data pwd =
  let salt =
    if String.is_empty data.salt then Mirage_crypto_rng.generate 8
    else data.salt
  in
  Derive.hash_encoded ~t_cost:data.t ~m_cost:data.m
    ~parallelism:data.parallelism ~pwd ~salt ~hash_len:32
    ~encoded_len:
      (Argon2.encoded_len ~t_cost:data.t ~m_cost:data.m
         ~parallelism:data.parallelism ~salt_len:(String.length salt)
         ~hash_len:32 ~kind:Argon2.ID)
