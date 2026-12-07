(** [Security] module contains client-side and server-side functions.

    Client-side functions: [generate_raw_hash], [keys_of], [public_key_of] and
    [sign].

    Server-side functions: [generate_hash], [verify_hash] and [verify]. *)

module Derive = Argon2.ID
(** [Derive] is the derivation module used. *)

module DSA = Mldsa.Mldsa87
(** [DSA] is the DSA module used. *)

type data = { t : int; m : int; parallelism : int; salt : string }
(** [data] contains important information when using [Derive]. *)

let public_key_of = DSA.verification_key_of_signing_key
let sign = DSA.sign
let verify = DSA.verify
let verify_hash pwd (hash : Derive.encoded) = Derive.verify ~encoded:hash ~pwd

(** [generate_hash data pwd] creates a new hash of [pwd] using [data].
    [data.salt] is not used if it is empty.

    See [generate_raw_hash] to gets the unformated hash. *)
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
         ~hash_len:4896 ~kind:Argon2.ID)

let generate_raw_hash data pwd =
  Derive.hash_raw ~t_cost:data.t ~m_cost:data.m ~parallelism:data.parallelism
    ~pwd ~salt:data.salt ~hash_len:32

(** [keys_of id data pwd] derives the private and public key from [pwd]. *)
let keys_of id data pwd =
  (match generate_raw_hash { data with salt = string_of_int id } pwd with
    | Ok key -> Argon2.ID.hash_to_string key
    | Error e -> failwith @@ Argon2.ErrorCodes.message e)
  |> DSA.signing_key_of_seed
  |> Result.map (fun priv -> (priv, public_key_of priv))
