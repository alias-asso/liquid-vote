type action = Vote | Delegate of int
type action_tree = Member of int | Delegate of int * int * action_tree list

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
      | _ -> acc)
    1 members
