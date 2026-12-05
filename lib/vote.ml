open Actor

let rec sort_members category members acc =
  match members with
  | h :: t -> (
      match h.actions |> ActionsMap.find_opt category with
      | Some Vote -> sort_members category t (h :: acc)
      | Some (Delegate a) ->
          if List.exists (fun m -> Unsigned.UInt64.equal a m.id) acc then
            sort_members category t (h :: acc)
          else sort_members category (t @ [ h ]) acc
      | None -> sort_members category t acc)
  | [] -> acc |> List.rev

type action_tree = { member : Actor.t; subs : action_tree list }

exception Cannot_insert

let insert_tree member category trees =
  match member.actions |> ActionsMap.find category with
  | Vote -> { member; subs = [] } :: trees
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
      | Some v -> v
      | None -> raise Cannot_insert)

let generate_trees category members =
  sort_members category members []
  |> List.fold_left (fun acc v -> insert_tree v category acc) []

let rec vote_power_tree member trees =
  match trees with
  | h :: t ->
      if Unsigned.UInt64.equal h.member.id member then
        let rec sum trees acc =
          match trees with h :: t -> sum t (acc + sum h.subs 1) | [] -> acc
        in
        sum h.subs 1
      else vote_power_tree member t
  | [] -> raise Not_found
