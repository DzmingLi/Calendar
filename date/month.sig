signature MONTH =
sig
  datatype t = Jan | Feb | Mar | Apr | May | Jun
             | Jul | Aug | Sep | Oct | Nov | Dec

  val all : t list
  val fromInt : int -> t  (* January = 1, December = 12. Raises Domain. *)
  val toInt : t -> int
  val fromString : string -> t option  (* Three-letter English name, case-insensitive. *)
  val toString : t -> string
  val compare : t * t -> order
  val shift : t * int -> t
end
