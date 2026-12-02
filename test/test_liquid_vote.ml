open Security
open Liquid_vote.Vote
module Actions = Map.Make (String)

let rec vote_power kind members member =
  List.fold_left
    (fun acc v ->
      match v.actions |> Actions.find_opt kind with
      | Some (Delegate m) ->
          acc + if m = member then vote_power kind members v.id else 0
      | Some Vote -> acc
      | None -> 0)
    1 members

let rec repr trees acc =
  match trees with
  | h :: t -> repr (h.subs @ t) (h.member.email :: acc)
  | [] -> acc |> List.rev |> String.concat ""

let member_a = new_member 0 "a" |> update_action "test" Vote
let member_b = new_member 1 "b" |> update_action "test" Vote
let member_c = new_member 2 "c" |> update_action "test" (Delegate 0)
let member_d = new_member 3 "d" |> update_action "test" (Delegate 2)

let () =
  let members = [ member_a; member_b ] in
  if vote_power "test" members 0 != 1 then failwith "invalid init for 0";
  if vote_power "test" members 1 != 1 then failwith "invalid init for 1";
  let members = member_c :: members in
  if vote_power "test" members 0 != 2 then failwith "invalid deleg for 0";
  if vote_power "test" members 1 != 1 then failwith "no";
  if vote_power "test" members 2 != 1 then failwith "invalid init for 1";
  let members = member_d :: members in
  if vote_power "test" members 0 != 3 then failwith "invalid double deleg for 0";
  if vote_power "test" members 1 != 1 then failwith "no";
  if vote_power "test" members 2 != 2 then failwith "invalid deleg for 2";
  if vote_power "test" members 3 != 1 then failwith "invalid init for 3";
  let sorted = sort_members "test" members [] in
  if
    not
    @@ String.equal "abcd"
         (sorted |> List.map (fun v -> v.email) |> String.concat "")
  then (
    List.iter (fun v -> print_string v.email) sorted;
    failwith "invalid sort");
  let trees = generate_trees "test" members in
  if not @@ String.equal (repr trees []) "bacd" then (
    print_endline @@ repr trees [];
    failwith "invalid forest");
  if vote_power "test" members 0 != vote_power_tree 0 trees then
    failwith "invalid vote_power_tree"
