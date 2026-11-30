open Liquid_vote.Vote

let () =
  let members = [ new_member 0 "a"; new_member 1 "b" ] in
  if vote_power "" members 0 != 1 then failwith "invalid init for 0";
  if vote_power "" members 1 != 1 then failwith "invalid init for 1";
  let members =
    (new_member 2 "b" |> update_action "test" (Delegate 0)) :: members
  in
  if vote_power "test" members 0 != 2 then failwith "invalid deleg for 0";
  if vote_power "test" members 1 != 1 then failwith "no";
  if vote_power "test" members 2 != 1 then failwith "invalid init for 1";
  let members =
    (new_member 3 "b" |> update_action "test" (Delegate 2)) :: members
  in
  if vote_power "test" members 0 != 3 then failwith "invalid double deleg for 0";
  if vote_power "test" members 1 != 1 then failwith "no";
  if vote_power "test" members 2 != 2 then failwith "invalid deleg for 2";
  if vote_power "test" members 3 != 1 then failwith "invalid init for 3"
