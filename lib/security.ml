(** [Security] module contains client-side and server-side functions. The
    submodule [Message] can signs and verify any messages

    Client-side functions: [generate_raw_hash], [keys_of] and [public_key_of].

    Server-side functions: [generate_hash] and [verify_hash]. *)

module Derive = Argon2.ID
(** [Derive] is the derivation module used. *)

module DSA = Mldsa.Mldsa87
(** [DSA] is the DSA module used. *)

type data = { t : int; m : int; parallelism : int; salt : string }
(** [data] contains important information when using [Derive]. *)

let public_key_of = DSA.verification_key_of_signing_key
let verify_hash pwd (hash : Derive.encoded) = Derive.verify ~encoded:hash ~pwd
let ( >>= ) a b = Result.map b a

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
  >>= fun priv -> (priv, public_key_of priv)

(** [Message] represents a possibly signed message sent by the client. *)
module Message = struct
  type t = { time : int64; data : string }
  type signed = { t : int64; d : string; signature : string }
  type error = Invalid_message

  let signed_of_string msg =
    match%bitstring Bitstring.bitstring_of_string msg with
    | {| time : 64; ln : 16; data : ln*8 : string; signature : DSA.signature_size * 8 : string |}
      ->
        Ok { t = time; d = data; signature }
    | {| _ |} -> Error Invalid_message

  let string_of_signed msg =
    let ln = String.length msg.d in
    [%bitstring
      {| msg.t : 64; ln : 16; msg.d : ln * 8 : string ; msg.signature : DSA.signature_size * 8 : string
  |}]
    |> Bitstring.string_of_bitstring

  let equal a b =
    Int64.equal a.t b.t
    && String.equal a.signature b.signature
    && String.equal a.d b.d

  let compare a b = Int64.sub a.time b.time
  let message_of_signed msg = { time = msg.t; data = msg.d }

  let string_of_message msg =
    let ln = String.length msg.data in
    let%bitstring v =
      {| msg.time : 64; ln : 16; msg.data : ln * 8 : string |}
    in
    Bitstring.string_of_bitstring v

  let signed_of_message msg signature =
    { t = msg.time; d = msg.data; signature }

  let verify pub_key msg =
    DSA.signature_of_octets msg.signature >>= fun signature ->
    DSA.verify pub_key
      ~message:(message_of_signed msg |> string_of_message)
      signature

  let sign priv_key msg =
    DSA.sign ~random:Mirage_crypto_rng.generate priv_key
      ~message:(string_of_message msg)
    >>= fun v -> DSA.signature_to_octets v |> signed_of_message msg
end
