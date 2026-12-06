type action = Vote | Delegate of Unsigned.uint64
type category = Administration | Development

let categories = [ Administration; Development ]

module ActionsMap = Map.Make (struct
  let power = function Administration -> 0 | Development -> 1

  type t = category

  let compare a b = power a - power b
end)

type actions_map = action ActionsMap.t

type t = {
  id : Unsigned.uint64;
  name : string;
  password : string;
  pub_key : string;
  actions : actions_map;
}

let compare a b = Stdlib.compare a.id b.id

let update_action category action actor =
  { actor with actions = actor.actions |> ActionsMap.add category action }
