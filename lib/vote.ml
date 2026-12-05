open Actor

type errors = Cannot_insert | Not_found

let rec sort_members category acc members =
  match members with
  | h :: t -> (
      match h.actions |> ActionsMap.find_opt category with
      | Some Vote -> sort_members category (h :: acc) t
      | Some (Delegate a) ->
          if List.exists (fun m -> Unsigned.UInt64.equal a m.id) acc then
            sort_members category (h :: acc) t
          else sort_members category acc (t @ [ h ])
      | None -> sort_members category acc t)
  | [] -> acc |> List.rev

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
      | None -> Error Cannot_insert)

let generate_trees category members =
  let members = sort_members category [] members in
  let rec reducer acc = function
    | [] -> Ok acc
    | h :: t -> (
        match insert_tree h category acc with
        | Ok v -> reducer v t
        | Error e -> Error e)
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
  | [] -> Error Not_found
