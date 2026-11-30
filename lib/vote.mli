type action = Vote | Delegate of int
type action_tree = Member of int | Delegate of int * int * action_tree list
type member = { id : int; email : string; actions : action Map.Make(String).t }

val new_member : int -> string -> member
val update_action : string -> action -> member -> member
val vote_power : string -> member list -> int -> int
