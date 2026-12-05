open Liquid_vote.Vote
open Liquid_vote.Actor

let rec vote_power kind members member =
  let member = Unsigned.UInt64.of_int member in
  List.fold_left
    (fun acc v ->
      match v.actions |> ActionsMap.find_opt kind with
      | Some (Delegate m) ->
          acc
          +
          if m = member then
            vote_power kind members (Unsigned.UInt64.to_int v.id)
          else 0
      | Some Vote -> acc
      | None -> 0)
    1 members

let rec repr trees acc =
  match trees with
  | h :: t -> repr (h.subs @ t) (h.member.name :: acc)
  | [] -> acc |> List.rev |> String.concat ""

let new_member id name =
  {
    id = Unsigned.UInt64.of_int id;
    name;
    password = "";
    pub_key = "";
    actions = ActionsMap.empty;
  }

let update_action category act member =
  { member with actions = member.actions |> ActionsMap.add category act }

let member_a = new_member 0 "a" |> update_action Administration Vote
let member_b = new_member 1 "b" |> update_action Administration Vote

let member_c =
  new_member 2 "c"
  |> update_action Administration (Delegate (Unsigned.UInt64.of_int 0))

let member_d =
  new_member 3 "d"
  |> update_action Administration (Delegate (Unsigned.UInt64.of_int 2))

let () =
  let members = [ member_a; member_b ] in
  if vote_power Administration members 0 != 1 then failwith "invalid init for 0";
  if vote_power Administration members 1 != 1 then failwith "invalid init for 1";
  let members = member_c :: members in
  if vote_power Administration members 0 != 2 then
    failwith "invalid deleg for 0";
  if vote_power Administration members 1 != 1 then failwith "no";
  if vote_power Administration members 2 != 1 then failwith "invalid init for 1";
  let members = member_d :: members in
  if vote_power Administration members 0 != 3 then
    failwith "invalid double deleg for 0";
  if vote_power Administration members 1 != 1 then failwith "no";
  if vote_power Administration members 2 != 2 then
    failwith "invalid deleg for 2";
  if vote_power Administration members 3 != 1 then failwith "invalid init for 3";
  let sorted =
    match sort_members Administration [] members with
    | Ok v -> v
    | Error _ -> failwith "cannot sort members"
  in
  if
    not
    @@ String.equal "abcd"
         (sorted |> List.map (fun v -> v.name) |> String.concat "")
  then (
    List.iter (fun v -> print_string v.name) sorted;
    failwith "invalid sort");
  let trees =
    match generate_trees Administration members with
    | Ok v -> v
    | Error _ -> failwith "cannot generate tree"
  in
  if not @@ String.equal (repr trees []) "bacd" then (
    print_endline @@ repr trees [];
    failwith "invalid forest");
  if
    vote_power Administration members 0
    !=
    match vote_power_tree (Unsigned.UInt64.of_int 0) trees with
    | Ok v -> v
    | Error _ -> failwith "example is not working"
  then failwith "invalid vote_power_tree"

let () =
  let member_a =
    new_member 0 "a"
    |> update_action Administration (Delegate (Unsigned.UInt64.of_int 2))
  in
  match
    sort_members Administration [] [ member_a; member_b; member_c; member_d ]
  with
  | Ok _ -> failwith "impossible state"
  | Error Cycle_in_delegations -> ()
  | Error _ -> failwith "invalid error"
