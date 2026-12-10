type action = Vote | Delegate of int64
type category = string

let categories = [ "administration"; "development" ]

module ActionsMap = Map.Make (struct
  type t = category

  let compare a b = String.compare a b
end)

type actions_map = action ActionsMap.t

type t = {
  id : int64;
  name : string;
  password : string;
  pub_key : string;
  actions : actions_map;
}

let compare a b = Stdlib.compare a.id b.id

let update_action category action actor =
  { actor with actions = actor.actions |> ActionsMap.add category action }
