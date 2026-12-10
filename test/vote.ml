open Liquid_vote.Vote
open Liquid_vote.Actor

let rec vote_power kind members member =
  let member = member in
  List.fold_left
    (fun acc v ->
      match v.actions |> ActionsMap.find_opt kind with
      | Some (Delegate m) ->
          acc + if Int64.equal m member then vote_power kind members v.id else 0
      | Some Vote -> acc
      | None -> 0)
    1 members

let rec repr trees acc =
  match trees with
  | h :: t -> repr (h.subs @ t) (h.member.name :: acc)
  | [] -> List.rev acc |> String.concat ""

let new_member id name =
  {
    id = Int64.of_int id;
    name;
    password = "";
    pub_key = "";
    actions = ActionsMap.empty;
  }

let update_action category act member =
  { member with actions = member.actions |> ActionsMap.add category act }

let member_a = new_member 0 "a" |> update_action "administration" Vote
let member_b = new_member 1 "b" |> update_action "administration" Vote

let member_c =
  new_member 2 "c" |> update_action "administration" (Delegate (Int64.of_int 0))

let member_d =
  new_member 3 "d" |> update_action "administration" (Delegate (Int64.of_int 2))

let () =
  let members = [ member_a; member_b; member_c; member_d ] in
  let sorted =
    match sort_members "administration" [] members with
    | Ok v -> v
    | Error (Actor_not_found id) ->
        failwith @@ Printf.sprintf "cannot not sort members: %Ld not found" id
    | Error Cycle_in_delegations -> failwith "cycle detected"
  in
  if
    not
    @@ String.equal "abcd"
         (sorted |> List.map (fun v -> v.name) |> String.concat "")
  then (
    List.iter (fun v -> print_string v.name) sorted;
    failwith "invalid sort");
  let trees =
    match generate_trees "administration" members with
    | Ok v -> v
    | Error _ -> failwith "cannot generate tree"
  in
  if not @@ String.equal (repr trees []) "bacd" then (
    print_endline @@ repr trees [];
    failwith "invalid forest");
  if
    vote_power "administration" members Int64.zero
    !=
    match vote_power_tree Int64.zero trees with
    | Ok v -> v
    | Error _ -> failwith "example is not working"
  then failwith "invalid vote_power_tree"

let () =
  let member_a =
    new_member 0 "a"
    |> update_action "administration" (Delegate (Int64.of_int 2))
  in
  match
    sort_members "administration" [] [ member_a; member_b; member_c; member_d ]
  with
  | Ok _ -> failwith "impossible state"
  | Error Cycle_in_delegations -> ()
  | Error _ -> failwith "invalid error"
