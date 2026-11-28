open Quepaxa
open Sim

let values = [| "alpha"; "bravo"; "charlie" |]

let check trace condition message =
  if not condition then failwith (message ^ "\n" ^ format_trace trace)

let check_safety values trace =
  let decisions = decisions trace in
  let decided_values = List.map (fun (_, _, (result : Proposer.decision)) -> result.value) decisions in
  let proposers = List.map (fun (_, id, _) -> id) decisions in
  check trace (List.for_all (fun value -> Array.mem value values) decided_values)
    "A proposer decided a value that was never submitted";
  check trace (List.length (List.sort_uniq String.compare decided_values) <= 1)
    "Proposers decided different values for the same slot";
  check trace (List.length (List.sort_uniq Int.compare proposers) = List.length proposers)
    "A proposer decided twice"

let check_deciders trace expected =
  let actual = List.sort Int.compare (List.map (fun (_, id, _) -> id) (decisions trace)) in
  check trace (actual = expected) "Unexpected set of proposers reached a decision"

let overlapping_paths () =
  let network direction rpc =
    match direction, rpc.proposer, rpc.recorder, rpc.step with
    | To_recorder, 0, 2, 4 -> [ 10 ]
    | To_proposer, 0, (0 | 1), 4 -> [ 5 ]
    | To_recorder, 1, 1, 4 -> [ 20 ]
    | _ -> [ 1 ]
  in
  let trace = run ~seed:42 ~starts:[ 0, 0; 1, 1 ] ~unreachable_recorders:[] ~network values in
  check_safety values trace;
  check_deciders trace [ 0; 1 ];
  match decisions trace with
  | [ (6, 0, { path = Fast; value = "alpha"; _ });
      (_, 1, { path = Slow; value = "alpha"; _ }) ] -> ()
  | _ -> check trace false "Expected an overlapping fast and slow decision for alpha"

let duplicate_and_stale_replies () =
  let network direction rpc =
    match direction, rpc.proposer, rpc.recorder, rpc.step with
    | To_recorder, 0, (1 | 2), 4 -> [ 20 ]
    | To_proposer, 1, 0, 4 -> [ 6 ]
    | To_proposer, 1, 1, 4 -> [ 1; 2 ]
    | To_proposer, 1, 2, 4 -> [ 4 ]
    | To_proposer, 1, 0, 5 -> [ 10 ]
    | To_proposer, 1, 2, 5 -> [ 3 ]
    | _ -> [ 1 ]
  in
  let trace = run ~seed:42 ~starts:[ 0, 0; 2, 1 ] ~unreachable_recorders:[] ~network values in
  check_safety values trace;
  check_deciders trace [ 0; 1 ];
  let broadcasts id =
    List.filter_map
      (function time, Broadcast (proposer, step) when proposer = id -> Some (time, step) | _ -> None)
      trace
  in
  check trace (broadcasts 1 = [ 2, 4; 7, 5; 11, 6 ])
    "Backup advanced before receiving two distinct replies for its current step";
  check trace (broadcasts 0 = [ 0, 4; 21, 6 ])
    "Preferred proposer failed to catch up directly to the backup's current step";
  check trace
    (List.for_all (fun (_, _, (result : Proposer.decision)) -> result.value = "bravo") (decisions trace))
    "Expected the backup's value to survive preferred proposer catch-up"

let quorum_loss () =
  let network direction _ = match direction with To_recorder -> [ 1 ] | To_proposer -> [ 1; 2 ] in
  let trace =
    run ~seed:42 ~starts:[ 0, 0; 1, 1 ] ~unreachable_recorders:[ 1; 2 ] ~network values
  in
  check_safety values trace;
  check_deciders trace [];
  check trace
    (List.for_all (function _, Broadcast (_, step) -> step = 4 | _ -> true) trace)
    "A proposer advanced with only one reachable recorder"

(* Test-only learner for applying the single-slot decisions as a ledger. *)
module Ledger = struct
  type t = { known : (int * string) list; applied : int; balance : int }

  let empty = { known = []; applied = 0; balance = 0 }

  let rec apply_ready ledger =
    let slot = ledger.applied + 1 in
    match List.assoc_opt slot ledger.known with
    | None -> ledger
    | Some command ->
        let balance =
          match command with
          | "credit-10" -> ledger.balance + 10
          | "double" -> ledger.balance * 2
          | "credit-3" -> ledger.balance + 3
          | _ -> failwith "Unknown ledger command"
        in
        apply_ready { ledger with applied = slot; balance }

  let learn ledger (slot, command) =
    match List.assoc_opt slot ledger.known with
    | Some known when known = command -> ledger
    | Some _ -> failwith "Conflicting commit for a known ledger slot"
    | None -> apply_ready { ledger with known = (slot, command) :: ledger.known }

  let log ledger = List.init ledger.applied (fun index -> List.assoc (index + 1) ledger.known)
end

let ledger_catch_up () =
  let network _ _ = [ 1 ] in
  let commit slot proposer unreachable_recorders command expected_path =
    let values = Array.copy values in
    values.(proposer) <- command;
    let trace = run ~seed:slot ~starts:[ 0, proposer ] ~unreachable_recorders ~network values in
    check_safety values trace;
    let result =
      match decisions trace with
      | [ (_, id, result) ] when id = proposer && result.value = command && result.path = expected_path -> result
      | _ -> failwith (Printf.sprintf "Unexpected decision for ledger slot %d\n%s" slot (format_trace trace))
    in
    (slot, result.value)
  in
  let slot1 = commit 1 0 [] "credit-10" Fast in
  let before_disconnect = Ledger.learn Ledger.empty slot1 in
  let slot2 = commit 2 1 [ 0 ] "double" Slow in
  let slot3 = commit 3 1 [ 0 ] "credit-3" Slow in
  let backup = List.fold_left Ledger.learn before_disconnect [ slot2; slot3 ] in
  let other_replica = List.fold_left Ledger.learn before_disconnect [ slot3; slot2 ] in
  let missing =
    List.filter (fun (slot, _) -> slot > before_disconnect.applied) backup.known
  in
  let deliver ledger slot = Ledger.learn ledger (slot, List.assoc slot missing) in
  let with_gap = deliver before_disconnect 3 in
  check [] (Ledger.log with_gap = [ "credit-10" ] && with_gap.balance = 10)
    "Returning replica applied a command before learning the missing slot";
  let caught_up = List.fold_left deliver with_gap [ 3; 2; 2; 3 ] in
  check [] (Ledger.log caught_up = [ "credit-10"; "double"; "credit-3" ])
    "Returning replica failed to preserve the exact ordered ledger";
  check []
    (caught_up.balance = 23 && List.for_all
       (fun peer -> Ledger.log caught_up = Ledger.log peer && caught_up.balance = peer.Ledger.balance)
       [ backup; other_replica ])
    "Returning replica failed to converge on the same ledger state"

let seeded_schedule seed =
  let rng = Random.State.make [| seed; 1 |] in
  let unreachable_recorders =
    match Random.State.int rng 4 with 3 -> [] | id -> [ id ]
  in
  let active = List.filter (fun id -> not (List.mem id unreachable_recorders)) [ 0; 1; 2 ] in
  let starts = List.map (fun id -> (Random.State.int rng 30, id)) active in
  let delay () = 1 + Random.State.int rng 40 in
  let network direction _ =
    let first = delay () in
    match direction with
    | To_proposer when Random.State.int rng 4 = 0 -> [ first; first + delay () ]
    | _ -> [ first ]
  in
  try
    let trace = run ~seed ~starts ~unreachable_recorders ~network values in
    check_safety values trace;
    check_deciders trace active;
    trace
  with Failure message -> failwith (Printf.sprintf "Seed %d\n%s" seed message)

let sweep () =
  let first = seeded_schedule 42 in
  check first (first = seeded_schedule 42) "Replaying seed 42 changed its trace";
  let reached_later_round = ref false in
  for seed = 0 to 499 do
    let trace = seeded_schedule seed in
    if List.exists (function _, Broadcast (_, step) -> step >= 8 | _ -> false) trace then
      reached_later_round := true
  done;
  check [] !reached_later_round "Seed sweep never reached a second consensus round"

let () =
  match Array.to_list Sys.argv with
  | [ _; "--seed"; seed ] -> print_endline (format_trace (seeded_schedule (int_of_string seed)))
  | [ _ ] ->
      List.iter
        (fun (name, scenario) ->
          try scenario () with Failure message -> failwith (name ^ "\n" ^ message))
        [ "Overlapping fast and slow paths", overlapping_paths;
          "Duplicate and stale replies with proposer catch-up", duplicate_and_stale_replies;
          "Loss of recorder quorum", quorum_loss;
          "Ledger catch-up after disconnection", ledger_catch_up;
          "500 seeded network schedules", sweep ]
  | _ ->
      prerr_endline "Usage: scenarios.exe [--seed N]";
      exit 2
