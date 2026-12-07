open Liquid_vote.Security

let common_data = { t = 4; m = 12; parallelism = 1; salt = "i am a salt" }
let () = Mirage_crypto_rng_unix.use_default ()

let () =
  let pass = "hello world" in
  let key, pub =
    match keys_of 12345678 common_data pass with
    | Ok v -> v
    | Error e -> failwith "error"
  in
  let msg = "message :D" in
  let signature =
    match
      sign ~random:(fun i -> Mirage_crypto_rng.generate i) key ~message:msg
    with
    | Ok v -> v
    | Error e -> failwith "invalid signing"
  in
  if not @@ verify pub ~message:msg signature then failwith "invalid signature";
  let key2, pub2 =
    match keys_of 12345678 common_data pass with
    | Ok v -> v
    | Error e -> failwith "error"
  in
  if
    not
    @@ String.equal
         (DSA.verification_key_to_octets pub)
         (DSA.verification_key_to_octets pub2)
  then failwith "pub keys are not the same";
  if
    not
    @@ String.equal
         (DSA.signing_key_to_octets key)
         (DSA.signing_key_to_octets key2)
  then failwith "priv keys are not the same"

let () =
  let pass = "i am a password" in
  let hash =
    match generate_hash ~data:common_data pass with
    | Ok v -> v
    | Error e -> failwith "cannot derive hash"
  in
  let res =
    match verify_hash pass hash with
    | Ok v -> v
    | Error e -> failwith "cannot verify hash"
  in
  if not res then failwith "invalid hash"
