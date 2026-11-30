type action = Vote | Delegate of int
type member = { id : int; email : string; actions : action Map.Make(String).t }
type action_tree = { member : member; subs : action_tree list }

val new_member : int -> string -> member
val update_action : string -> action -> member -> member
val vote_power : string -> member list -> int -> int
val generate_trees : string -> member list -> action_tree list
val sort_members : string -> member list -> member list -> member list
