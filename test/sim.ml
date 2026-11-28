open Quepaxa

type rpc = { proposer : int; recorder : int; step : int }
type direction = To_recorder | To_proposer
type message = Request of request | Reply of reply
type event = Start of int | Deliver of rpc * message

type observation =
  | Broadcast of int * int
  | Delivered of direction * rpc
  | Dropped of direction * rpc
  | Decision of int * Proposer.decision

let describe_packet direction rpc =
  let kind = match direction with To_recorder -> "request" | To_proposer -> "reply" in
  Printf.sprintf "%s for step %d (proposer %d, recorder %d)"
    kind rpc.step rpc.proposer rpc.recorder

let format_trace trace =
  let describe = function
    | Broadcast (id, step) -> Printf.sprintf "proposer %d broadcasts step %d" id step
    | Delivered (direction, rpc) -> "deliver " ^ describe_packet direction rpc
    | Dropped (direction, rpc) -> "drop " ^ describe_packet direction rpc
    | Decision (id, result) ->
        let path = match result.path with Fast -> "fast" | Slow -> "slow" in
        Printf.sprintf "proposer %d decides %S at step %d (%s)" id result.value result.step path
  in
  trace
  |> List.map (fun (time, observation) -> Printf.sprintf "%4d ms  %s" time (describe observation))
  |> String.concat "\n"

(* [network] returns delivery delays. An empty list drops the packet, and
   multiple delays deliver copies of the same packet. *)
let run ~seed ~starts ~unreachable_recorders ~network values =
  let count = Array.length values in
  let priorities = Random.State.make [| seed; 0 |] in
  let recorders = Array.make count Recorder.empty in
  let proposers = Array.make count None in
  let pending = ref [] in
  let trace = ref [] in
  let observe time observation = trace := (time, observation) :: !trace in
  let schedule time event =
    (* On a tie, earlier inserts are delivered first. *)
    pending := List.merge (fun (a, _) (b, _) -> Int.compare a b) !pending [ time, event ]
  in
  let direction = function Request _ -> To_recorder | Reply _ -> To_proposer in
  let send time rpc message =
    let direction = direction message in
    let delays =
      if List.mem rpc.recorder unreachable_recorders then [] else network direction rpc
    in
    match delays with
    | [] -> observe time (Dropped (direction, rpc))
    | delays -> List.iter (fun delay -> schedule (time + delay) (Deliver (rpc, message))) delays
  in
  let broadcast time proposer state =
    proposers.(proposer) <- Some state;
    let step = Proposer.step state in
    observe time (Broadcast (proposer, step));
    Array.iteri
      (fun recorder _ ->
        let request = Proposer.request state ~random_priority:(Random.State.bits priorities) in
        send time { proposer; recorder; step } (Request request))
      recorders
  in
  let deliver time rpc = function
    | Request request ->
        let state, reply = Recorder.record recorders.(rpc.recorder) request in
        recorders.(rpc.recorder) <- state;
        send time rpc (Reply reply)
    | Reply reply ->
        match proposers.(rpc.proposer) with
        | None -> ()
        | Some state ->
            match Proposer.receive state ~recorder:rpc.recorder ~sent_step:rpc.step reply with
            | Waiting state -> proposers.(rpc.proposer) <- Some state
            | Broadcast state -> broadcast time rpc.proposer state
            | Decided result ->
                proposers.(rpc.proposer) <- None;
                observe time (Decision (rpc.proposer, result))
  in
  List.iter (fun (time, id) -> schedule time (Start id)) starts;
  let rec drain remaining =
    match !pending with
    | [] -> List.rev !trace
    | (time, event) :: rest ->
        if remaining = 0 then failwith "Simulation exceeded its event budget";
        pending := rest;
        (match event with
        | Start id ->
            broadcast time id
              (Proposer.start ~id ~preferred:(id = 0) ~recorders:count values.(id))
        | Deliver (rpc, message) ->
            observe time (Delivered (direction message, rpc));
            deliver time rpc message);
        drain (remaining - 1)
  in
  try drain 2_000 with exn ->
    failwith (Printf.sprintf "%s\n%s" (Printexc.to_string exn) (format_trace (List.rev !trace)))

let decisions trace =
  List.filter_map (function time, Decision (id, result) -> Some (time, id, result) | _ -> None) trace
