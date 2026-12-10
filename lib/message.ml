(** [Message] represents a possibly signed message sent by the client. *)

open Security

module type Kind = sig
  type t

  val of_bitstring : Bitstring.t -> t
  val to_bitstring : t -> Bitstring.t
  val equal : t -> t -> bool
end

module type S = sig
  type value
  type t = { time : int64; data : value }
  type signed
  type error

  val signed_of_string : string -> (signed, error) result
  val string_of_signed : signed -> string
  val equal : signed -> signed -> bool
  val verify : DSA.verification_key -> signed -> (bool, DSA.error) result
  val sign : DSA.signing_key -> t -> (signed, DSA.error) result
end

module Make (Msg : Kind) = struct
  type value = Msg.t
  type t = { time : int64; data : Msg.t }
  type signed = { time : int64; data : Msg.t; signature : string }
  type error = Invalid_message

  let ( >>= ) a b = Result.map b a

  let signed_of_string msg =
    match%bitstring Bitstring.bitstring_of_string msg with
    | {| time : 64; ln : 16; data : ln*8 : bitstring; signature : DSA.signature_size * 8 : string |}
      ->
        Ok { time; data = Msg.of_bitstring data; signature }
    | {| _ |} -> Error Invalid_message

  let string_of_signed msg =
    let bit = Msg.to_bitstring msg.data in
    let ln = Bitstring.bitstring_length bit in
    [%bitstring
      {| msg.time : 64; ln/8 : 16; bit : ln : bitstring ; msg.signature : DSA.signature_size * 8 : string
  |}]
    |> Bitstring.string_of_bitstring

  let equal a b =
    Int64.equal a.time b.time
    && String.equal a.signature b.signature
    && Msg.equal a.data b.data

  let compare a b = Int64.sub a.time b.time
  let message_of_signed msg = { time = msg.time; data = msg.data }

  let string_of_message (msg : t) =
    let bit = Msg.to_bitstring msg.data in
    let ln = Bitstring.bitstring_length bit in
    let%bitstring v = {| msg.time : 64; ln : 16; bit : ln : bitstring |} in
    Bitstring.string_of_bitstring v

  let signed_of_message (msg : t) signature =
    { time = msg.time; data = msg.data; signature }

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

module Update_action = Make (Msg.Update_action)
