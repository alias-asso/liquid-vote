module Derive = Argon2.ID
module DSA = Mldsa.Mldsa87
module Hash = Digestif.SHA3_256

type data = { t : int; m : int; parallelism : int; salt : string }

(** `keys_of` derives the private and public key from `password`. *)
let keys_of password =
  let g =
    Mirage_crypto_rng.create ~seed:password
      ~time:(fun () -> Int64.max_int)
      (module Mirage_crypto_rng.Fortuna)
  in
  DSA.generate ~random:(fun i -> Mirage_crypto_rng.generate ~g i) ()

let public_key_of = DSA.verification_key_of_signing_key
let sign = DSA.sign
let verify = DSA.verify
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
         ~hash_len:4896 ~kind:Argon2.ID)
