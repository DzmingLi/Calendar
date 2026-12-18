signature TIME_OF_DAY =
sig
  eqtype t
  exception TimeOfDay

  (* Clock fields without a date or zone. Invalid fields raise TimeOfDay.
     Hours are 00..23, minutes 00..59 and seconds 00..60. A second of 60
     denotes a positive leap second. Verifying its occurrence needs a date
     and a time zone, which the caller supplies outside this module. *)
  val time : {hour : int, minute : int, second : int} -> t
  val hour : t -> int
  val minute : t -> int
  val second : t -> int
  val compare : t * t -> order
  val equal : t * t -> bool

  val toString : t -> string  (* HH:MM:SS *)
  (* Accept HH:MM:SS, HHMMSS or HH:MM (short input implies zero seconds).
     Require the entire string and reject zone suffixes. *)
  val fromString : string -> t option
  val toStringIso8601Basic : t -> string  (* HHMMSS *)
end
