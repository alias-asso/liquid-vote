type action_tree = { member : Actor.t; subs : action_tree list }
type errors = Cycle_in_delegations | Actor_not_found of Unsigned.uint64

val generate_trees :
  Actor.category -> Actor.t list -> (action_tree list, errors) result

val sort_members :
  Actor.category ->
  Actor.t list ->
  Actor.t list ->
  (Actor.t list, errors) result

val vote_power_tree :
  Unsigned.uint64 -> action_tree list -> (int, errors) result
