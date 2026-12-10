type t = { category : string; action : int64 option }

let of_bitstring bit =
  match%bitstring bit with
  | {| ln : 8; category : ln*8 : string; action : 64 |} ->
      {
        category;
        action = (if action != Int64.zero then Some action else None);
      }

let to_bitstring msg =
  let ln = String.length msg.category in
  let action = match msg.action with Some v -> v | None -> Int64.zero in
  [%bitstring {| ln : 8; msg.category : ln * 8 : string; action : 64 |}]

let equal a b = String.equal a.category b.category && a.action == b.action
