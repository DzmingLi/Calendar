signature TIME =
sig
  (* An absolute instant, to the second. Its UTC date must fit Date.t. *)
  eqtype t
  exception Time
  type localTime = {date : Date.t, time : TimeOfDay.t}

  structure Zone :
  sig
    eqtype t
    val utc : t
    (* Fixed offsets in minutes east of UTC. Outside ~1439..1439 raises Time. *)
    val fromMinutes : int -> t
    val toMinutes : t -> int
  end

  (* The zone belongs to the conversion. A local reading alone does not
     identify an instant. Out-of-range dates and invalid leap seconds raise Time. *)
  val fromLocal : localTime * Zone.t -> t
  val toLocal : t * Zone.t -> localTime
  val now : unit -> t
  val compare : t * t -> order
  val equal : t * t -> bool

  (* ISO 8601 basic format with whole seconds.
     UTC requires YYYYMMDDTHHMMSSZ. Local requires YYYYMMDDTHHMMSS.
     Invalid input returns NONE. A local leap second is checked in fromLocal. *)
  val fromString : string -> t option
  val toString : t -> string
  val localFromString : string -> localTime option
  val localToString : localTime -> string

  (* Signed whole seconds, counting known positive leap seconds.
     Addition outside the supported UTC range raises Time. *)
  val + : t * LargeInt.int -> t
  val - : t * t -> LargeInt.int
end
