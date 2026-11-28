(** The concrete QuePaxa protocol for one slot with fixed membership. *)

type request
type reply

module Recorder : sig
  type t

  val empty : t
  val record : t -> request -> t * reply
end

module Proposer : sig
  type t
  type path = Fast | Slow
  type decision = { value : string; path : path; step : int }
  type update = Waiting of t | Broadcast of t | Decided of decision

  (** Recorder IDs run from [0] to [recorders - 1]. All proposers must agree
      on which unique proposer, if any, is preferred for this slot. *)
  val start : id:int -> preferred:bool -> recorders:int -> string -> t

  val step : t -> int

  (** Build one request per recorder. The caller supplies independent random
      priority draws, each in [0, max_int - 1). *)
  val request : t -> random_priority:int -> request

  (** [sent_step] identifies the broadcast that produced this reply. A quorum
      of distinct recorders either decides, advances, or catches up. *)
  val receive : t -> recorder:int -> sent_step:int -> reply -> update
end
