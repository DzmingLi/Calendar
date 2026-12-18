signature WEEKDAY =
sig
  datatype t = Mon | Tue | Wed | Thu | Fri | Sat | Sun

  val fromInt : int -> t  (* Sunday = 0, Saturday = 6. Raises Domain. *)
  val toInt : t -> int
  val iso8601WeekdayNumber : t -> int  (* Monday = 1, Sunday = 7. *)
  val toString : t -> string
  val compare : t * t -> order
  val shift : t * int -> t
end
