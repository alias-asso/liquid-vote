open Liquid_vote.Security

let () =
  let pub, key =
    match
      keys_of
        ~data:{ t = 4; m = 12; parallelism = 1; salt = "i am a salt" }
        "hello world"
    with
    | Ok v -> v
    | Error `Invalid_length -> failwith "invalid length"
    | Error e -> failwith "invalid key derivation"
  in
  let signature = sign ~key "message :D" in
  if not @@ verify ~key:pub signature ~msg:"message :D" then
    failwith "invalid signature"
