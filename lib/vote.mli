type action = Vote | Delegate of int
type voter = { id : int; email : string; actions : action Map.Make(String).t }
type action_tree = { member : voter; subs : action_tree list }

exception Cannot_insert

val new_member : int -> string -> voter
val update_action : string -> action -> voter -> voter
val generate_trees : string -> voter list -> action_tree list
val sort_members : string -> voter list -> voter list -> voter list
val vote_power_tree : int -> action_tree list -> int
