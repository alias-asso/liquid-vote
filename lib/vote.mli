type action_tree = { member : Actor.t; subs : action_tree list }
type errors = Cannot_insert | Not_found

val generate_trees :
  Actor.categories -> Actor.t list -> (action_tree list, errors) result

val sort_members :
  Actor.categories -> Actor.t list -> Actor.t list -> Actor.t list

val vote_power_tree :
  Unsigned.uint64 -> action_tree list -> (int, errors) result
