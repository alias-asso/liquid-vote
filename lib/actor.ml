type action = Vote | Delegate of Unsigned.uint64
type categories = Administration | Development

module ActionsMap = Map.Make (struct
  let power = function Administration -> 0 | Development -> 1

  type t = categories

  let compare a b = power a - power b
end)

type actions = action ActionsMap.t

type t = {
  id : Unsigned.uint64;
  name : string;
  password : string;
  pub_key : string;
  actions : actions;
}

let update_action category action actor =
  { actor with actions = actor.actions |> ActionsMap.add category action }
