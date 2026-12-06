open Actor

type vote_modifier = { category : category; action : action }
type user_modifier = { time : int64; change : vote_modifier }

type user_db = {
  id : Unsigned.uint64;
  name : string;
  modifications : user_modifier list;
}

type users_db = user_db list

let base_actions =
  ActionsMap.of_list @@ List.map (fun cat -> (cat, Vote)) categories

let get_actions_map ?before user db =
  let user_db = List.find (fun v -> v.id == user) db in
  List.sort
    (fun a b -> Int64.sub a.time b.time |> Int64.to_int)
    user_db.modifications
  |> List.fold_left
       (fun acc v ->
         match before with
         | None -> ActionsMap.add v.change.category v.change.action acc
         | Some t ->
             if Int64.compare v.time t > 0 then acc
             else ActionsMap.add v.change.category v.change.action acc)
       base_actions

(** `merge_actions t actions` assumes that `actions` is sorted *)
let merge_actions t modifiers =
  let before, after =
    List.fold_left
      (fun (before, after) v ->
        if Int64.compare v.time t < 0 then (v :: before, after)
        else (before, v :: after))
      ([], []) modifiers
  in
  let before =
    List.fold_left
      (fun acc v -> ActionsMap.add v.change.category v acc)
      ActionsMap.empty (List.rev before)
    |> ActionsMap.bindings
    |> List.map (fun (a, b) -> b)
  in
  before @ List.rev after

let insert_actions action user =
  {
    user with
    modifications =
      { time = Unix.time () |> Int64.of_float; change = action }
      :: user.modifications;
  }
