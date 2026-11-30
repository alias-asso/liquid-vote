type action = Vote | Delegate of int
type member = { id : int; email : string; actions : action Map.Make(String).t }
type action_tree = { member : member; subs : action_tree list }

exception Cannot_insert

val new_member : int -> string -> member
val update_action : string -> action -> member -> member
val generate_trees : string -> member list -> action_tree list
val sort_members : string -> member list -> member list -> member list
val vote_power_tree : int -> action_tree list -> int
