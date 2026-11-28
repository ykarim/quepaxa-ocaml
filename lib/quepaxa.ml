type proposal = { priority : int; proposer : int; value : string }
type request = { step : int; proposal : proposal }
type reply = { step : int; first : proposal; previous_best : proposal option }

let preferred_priority = max_int

let better left right =
  let order = Int.compare left.priority right.priority in
  if order > 0 then left
  else if order < 0 then right
  else
    let order = Int.compare left.proposer right.proposer in
    if order > 0 || (order = 0 && String.compare left.value right.value >= 0)
    then left else right

module Recorder = struct
  type interval = { summary : reply; best : proposal }
  type t = interval option

  let empty = None

  let record state (request : request) =
    let new_interval previous_best =
      let { step; proposal } = request in
      { summary = { step; first = proposal; previous_best }; best = proposal }
    in
    let interval =
      match state with
      | None -> new_interval None
      | Some interval when request.step < interval.summary.step -> interval
      | Some interval when request.step = interval.summary.step ->
          { interval with best = better interval.best request.proposal }
      | Some interval when request.step = interval.summary.step + 1 ->
          new_interval (Some interval.best)
      | Some _ -> new_interval None
    in
    (Some interval, interval.summary)
end

module Proposer = struct
  type t = {
    id : int;
    preferred : bool;
    recorders : int;
    step : int;
    proposal : proposal;
    replies : (int * reply) list;
  }

  type path = Fast | Slow
  type decision = { value : string; path : path; step : int }
  type update = Waiting of t | Broadcast of t | Decided of decision

  let start ~id ~preferred ~recorders value =
    if recorders < 1 then invalid_arg "QuePaxa requires at least one recorder";
    let proposal = { priority = preferred_priority; proposer = id; value } in
    { id; preferred; recorders; step = 4; proposal; replies = [] }

  let step (state : t) = state.step

  let request (state : t) ~random_priority =
    let proposal =
      if state.step mod 4 = 0 && (state.step > 4 || not state.preferred) then (
        if random_priority < 0 || random_priority >= preferred_priority - 1 then
          invalid_arg "QuePaxa random priority out of range";
        { state.proposal with priority = random_priority + 1; proposer = state.id })
      else state.proposal
    in
    { step = state.step; proposal }

  let finish_step (state : t) newest_reply replies =
    let broadcast step proposal =
      Broadcast { state with step; proposal; replies = [] }
    in
    let advance = broadcast (state.step + 1) in
    let decide path (proposal : proposal) =
      Decided { value = proposal.value; path; step = state.step }
    in
    match List.find_opt (fun (_, (reply : reply)) -> reply.step > state.step) replies with
    | Some (_, reply) -> broadcast reply.step reply.first
    | None ->
        let previous_best () =
          List.fold_left
            (fun best (_, reply) ->
              match best, reply.previous_best with
              | best, None -> best
              | None, previous -> previous
              | Some best, Some previous -> Some (better best previous))
            None replies
        in
        match state.step mod 4 with
        | 0 ->
            (* The first proposal at each recorder is fixed for this step. *)
            if List.for_all
                 (fun (_, reply) -> reply.first.priority = preferred_priority)
                 replies
            then decide Fast newest_reply.first
            else
              let best =
                List.fold_left (fun best (_, reply) -> better best reply.first)
                  newest_reply.first replies
              in
              advance best
        | 1 -> advance state.proposal
        | 2 ->
            if Some state.proposal = previous_best () then decide Slow state.proposal
            else advance state.proposal
        | _ ->
            (* The quorum that enabled phase 3 intersects this quorum. *)
            match previous_best () with
            | Some proposal -> advance proposal
            | None -> failwith "QuePaxa phase 3 requires a phase-2 aggregate"

  let receive (state : t) ~recorder ~sent_step (reply : reply) =
    if recorder < 0 || recorder >= state.recorders then invalid_arg "Unknown recorder";
    if sent_step <> state.step || List.mem_assoc recorder state.replies then Waiting state
    else
      let replies = (recorder, reply) :: state.replies in
      if List.length replies > state.recorders / 2 then finish_step state reply replies
      else Waiting { state with replies }
end
