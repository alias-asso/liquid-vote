type action = Vote | Delegate of int

module Actions = Map.Make (String)

type member = { id : int; email : string; actions : action Actions.t }

let new_member id email = { id; email; actions = Actions.empty }

let update_action kind action member =
  {
    id = member.id;
    email = member.email;
    actions = Actions.add kind action member.actions;
  }

let rec vote_power kind members member =
  List.fold_left
    (fun acc v ->
      match v.actions |> Actions.find_opt kind with
      | Some (Delegate m) ->
          acc + if m = member then vote_power kind members v.id else 0
      | Some Vote -> acc
      | None -> 0)
    1 members

let rec sort_members kind members acc =
  match members with
  | h :: t -> (
      match h.actions |> Actions.find_opt kind with
      | Some Vote -> sort_members kind t (h :: acc)
      | Some (Delegate a) ->
          if List.exists (fun m -> m.id == a) acc then
            sort_members kind t (h :: acc)
          else sort_members kind (t @ [ h ]) acc
      | None -> sort_members kind t acc)
  | [] -> acc |> List.rev

type action_tree = { member : member; subs : action_tree list }

let insert_tree member kind trees =
  match member.actions |> Actions.find kind with
  | Vote -> { member; subs = [] } :: trees
  | Delegate deleg -> (
      let rec insert before id trees =
        match trees with
        | h :: t -> (
            if
              (* found *)
              h.member.id == id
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
      | None -> failwith "cannot insert")

let generate_trees kind members =
  sort_members kind members []
  |> List.fold_left (fun acc v -> insert_tree v kind acc) []
