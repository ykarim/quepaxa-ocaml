open Quepaxa

type event =
  | Start of int
  | Request of int * int * int * request
  | Reply of int * int * int * reply

let proposals = [| "alpha"; "bravo"; "charlie" |]
let link_delays = [| 1; 2; 3 |]

let simulate ~hedge_delay ~seed ~preferred_lag ~preferred_available =
  let count = Array.length link_delays in
  let rng = Random.State.make [| seed |] in
  let recorders = Array.make count Recorder.empty in
  let proposers = Array.make (Array.length proposals) None in
  let decision = ref None in
  let events = ref [] in
  let schedule time event =
    events := List.merge (fun (a, _) (b, _) -> Int.compare a b) !events [ (time, event) ]
  in
  let broadcast time id state =
    proposers.(id) <- Some state;
    let step = Proposer.step state in
    Printf.printf "%3d ms  proposer %d broadcasts step %d\n" time id step;
    Array.iteri
      (fun recorder delay ->
        let lag = if id = 0 then preferred_lag else 0 in
        let request = Proposer.request state ~random_priority:(Random.State.bits rng) in
        schedule (time + delay + lag) (Request (id, recorder, step, request)))
      link_delays
  in
  Array.iteri
    (fun id _ ->
      if id <> 0 || preferred_available then schedule (id * hedge_delay) (Start id))
    proposals;
  let rec run () =
    match !events with
    | [] -> ()
    | (time, event) :: pending ->
        events := pending;
        (match event with
        | Start id ->
            if Option.is_none !decision then
              broadcast time id
                (Proposer.start ~id ~preferred:(id = 0) ~recorders:count proposals.(id))
        | Request (id, recorder, step, request) ->
            let state, reply = Recorder.record recorders.(recorder) request in
            recorders.(recorder) <- state;
            schedule (time + link_delays.(recorder)) (Reply (id, recorder, step, reply))
        | Reply (id, recorder, step, reply) ->
            match proposers.(id) with
            | None -> ()
            | Some state ->
                match Proposer.receive state ~recorder ~sent_step:step reply with
                | Waiting state -> proposers.(id) <- Some state
                | Broadcast state -> broadcast time id state
                | Decided result ->
                    proposers.(id) <- None;
                    (match !decision with
                    | None -> decision := Some result.value
                    | Some value when value = result.value -> ()
                    | Some _ -> failwith "Proposers decided different values");
                    let path = match result.path with Fast -> "fast" | Slow -> "slow" in
                    Printf.printf "%3d ms  proposer %d decides %S at step %d (%s path)\n"
                      time id result.value result.step path);
        run ()
  in
  run ();
  if Option.is_none !decision then failwith "Simulation ended without a decision"

let () =
  let hedge_delay = ref 5 in
  let preferred_lag = ref 20 in
  let seed = ref 42 in
  let options =
    [ ("--hedge-delay", Arg.Set_int hedge_delay, "MS  Delay between backup starts (default 5)");
      ("--preferred-lag", Arg.Set_int preferred_lag, "MS  Extra request delay in the slow scenario (default 20)");
      ("--seed", Arg.Set_int seed, "N  Seed for proposal priorities (default 42)") ]
  in
  Arg.parse options (fun arg -> raise (Arg.Bad ("Unexpected argument " ^ arg)))
    "Usage: demo [options]";
  let max_duration = max_int / 4 in
  if !hedge_delay < 0 || !preferred_lag < 0
     || !hedge_delay > max_duration || !preferred_lag > max_duration then (
    Printf.eprintf "Delays must be between 0 and %d ms\n" max_duration;
    exit 2);
  let scenario title ~preferred_lag ~preferred_available =
    Printf.printf "\n%s\n" title;
    simulate ~hedge_delay:!hedge_delay ~seed:!seed ~preferred_lag ~preferred_available
  in
  scenario "Healthy preferred proposer" ~preferred_lag:0 ~preferred_available:true;
  scenario "Slow preferred proposer" ~preferred_lag:!preferred_lag ~preferred_available:true;
  scenario "Unavailable preferred proposer" ~preferred_lag:0 ~preferred_available:false
