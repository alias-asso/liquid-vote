open Actor

type errors = Cycle_in_delegations | Actor_not_found of Unsigned.uint64

let sort_members category acc members =
  let seen_map = Hashtbl.create @@ List.length members in
  let rec reducer category acc = function
    | h :: t -> (
        match h.actions |> ActionsMap.find_opt category with
        | Some Vote ->
            Hashtbl.clear seen_map;
            reducer category (h :: acc) t
        | Some (Delegate a) ->
            if List.exists (fun m -> Unsigned.UInt64.equal a m.id) acc then (
              Hashtbl.clear seen_map;
              reducer category (h :: acc) t)
            else if Hashtbl.mem seen_map h then Error Cycle_in_delegations
            else (
              Hashtbl.add seen_map h true;
              reducer category acc (t @ [ h ]))
        | None -> reducer category acc t)
    | [] -> Ok (acc |> List.rev)
  in
  reducer category acc members

type action_tree = { member : Actor.t; subs : action_tree list }

let insert_tree member category trees =
  match member.actions |> ActionsMap.find category with
  | Vote -> Ok ({ member; subs = [] } :: trees)
  | Delegate deleg -> (
      let rec insert before id trees =
        match trees with
        | h :: t -> (
            if
              (* found *)
              Unsigned.UInt64.equal h.member.id id
            then
              Some
                (before
                @ { member = h.member; subs = { member; subs = [] } :: h.subs }
                  :: t)
            else
              match insert [] id h.subs with
              (* inserting in its subs *)
              | Some v -> Some (before @ ({ member = h.member; subs = v } :: t))
              (* continue searching *)
              | None -> insert (h :: before) id t)
        | [] -> None
      in
      match insert [] deleg trees with
      | Some v -> Ok v
      | None -> Error (Actor_not_found deleg))

let ( let* ) = Result.bind

let generate_trees category members =
  let* members = sort_members category [] members in
  let rec reducer acc = function
    | [] -> Ok acc
    | h :: t -> (
        match insert_tree h category acc with
        | Ok v -> reducer v t
        | Error e ->
            failwith "impossible state: actor not found but sort succeeded")
  in
  reducer [] members

let rec vote_power_tree member trees =
  match trees with
  | h :: t ->
      if Unsigned.UInt64.equal h.member.id member then
        let rec sum trees acc =
          match trees with h :: t -> sum t (acc + sum h.subs 1) | [] -> acc
        in
        Ok (sum h.subs 1)
      else vote_power_tree member t
  | [] -> Error (Actor_not_found member)
