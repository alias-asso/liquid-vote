open Liquid_vote.Security

let common_data = { t = 4; m = 12; parallelism = 1; salt = "i am a salt" }

let () =
  let pass = "hello world" in
  let pub, key =
    match keys_of ~data:common_data pass with
    | Ok v -> v
    | Error `Invalid_length -> failwith "invalid length"
    | Error e -> failwith "invalid key derivation"
  in
  let msg = "message :D" in
  let signature = sign ~key msg in
  if not @@ verify ~key:pub signature ~msg then failwith "invalid signature";
  let pub2, key2 =
    match keys_of ~data:common_data pass with
    | Ok v -> v
    | Error e -> failwith "cannot recreate key"
  in
  if not @@ String.equal (Curve.pub_to_octets pub) (Curve.pub_to_octets pub2)
  then failwith "pub keys are not the same";
  if not @@ String.equal (Curve.priv_to_octets key) (Curve.priv_to_octets key2)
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
