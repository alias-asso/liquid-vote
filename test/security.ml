open Liquid_vote.Security

let common_data = { t = 4; m = 12; parallelism = 1; salt = "i am a salt" }
let () = Mirage_crypto_rng_unix.use_default ()

module StringMessage = Liquid_vote.Message.Make (struct
  type t = string

  let of_bitstring = Bitstring.string_of_bitstring
  let to_bitstring = Bitstring.bitstring_of_string
  let equal = String.equal
end)

let () =
  let pass = "hello world" in
  let key, pub =
    match keys_of 12345678 common_data pass with
    | Ok v -> v
    | Error e -> failwith "error"
  in
  let open StringMessage in
  let msg =
    match sign key { time = 0L; data = "message :D" } with
    | Ok v -> v
    | Error e -> failwith "invalid signing"
  in
  let res =
    match verify pub msg with
    | Ok v -> v
    | _ -> failwith "cannot verify signature"
  in
  if not @@ res then failwith "invalid signature";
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
  then failwith "priv keys are not the same";
  let res =
    match string_of_signed msg |> signed_of_string with
    | Ok v -> v
    | _ -> failwith "invalid encoding/decoding"
  in
  if not @@ equal res msg then failwith "signed messages are not the same"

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
