signature DATE =
sig
  (* The two type parameters track whether month and day are known. *)
  eqtype known
  eqtype missing
  eqtype ('month, 'day) date
  type year = (missing, missing) date
  type yearMonth = (known, missing) date
  type t = (known, known) date
  exception Date  (* Invalid fields or out-of-range arithmetic. *)

  (* Proleptic Gregorian calendar, years 0000..9999. No normalization. *)
  val fromYear : int -> year
  val fromYearMonth : {year : int, month : Month.t} -> yearMonth
  val date : {year : int, month : Month.t, day : int} -> t
  val year : ('m, 'd) date -> int
  val month : (known, 'd) date -> Month.t
  val day : t -> int
  val compare : ('m, 'd) date * ('m, 'd) date -> order
  val equal : ('m, 'd) date * ('m, 'd) date -> bool
  val isLeapYear : int -> bool
  val daysInMonth : {year : int, month : Month.t} -> int
  (* Inclusive range of complete dates at this precision. *)
  val bounds : ('m, 'd) date -> {min : t, max : t}

  val toString : ('m, 'd) date -> string  (* YYYY, YYYY-MM or YYYY-MM-DD *)
  val toStringIso8601Basic : t -> string  (* YYYYMMDD *)

  (* TODO(option-specialization): When Standard ML compilers support native
     niche optimization for Date.t option, check that NONE and SOME dates
     each fit in one word while retaining the standard option API. *)
  (* Accept both ISO 8601 calendar forms (YYYY-MM-DD and YYYYMMDD),
     the year-first YYYY/MM/DD common in East Asia, and DD MMM YYYY
     with a three-letter English month. A four-digit year avoids guessing
     the century. Year-first slashes and named months avoid the day/month
     ambiguity of inputs such as 03/04/2026.
     Ignore surrounding whitespace and the case of English month names.
     In separated forms, the numeric month and day may omit leading zeros.
     The compact form always requires eight digits. *)
  val fromString : string -> t option
  (* For input of unknown precision. Also accept YYYY and YYYY-MM,
     with the same optional month padding, slash and whitespace rules. *)
  datatype partial = Year of year | YearMonth of yearMonth | Full of t
  val partialFromString : string -> partial option
  val partialToString : partial -> string
  (* Read exactly eight digits at the given zero-based position. *)
  val fromStringIso8601Basic : string * int -> t option

  val weekDay : t -> Weekday.t
  val ordinalDate : t -> int
  val weekNumberAndYear : t -> int * int  (* ISO week, ISO year *)
  val weekNumber : t -> int
  val + : t * int -> t  (* shift by a signed number of days *)
  val - : t * t -> int  (* signed difference in days, first minus second *)
  (* Preserve precision. Shifting a complete date by months or years
     would require a policy for missing days, such as February 31. *)
  val addMonths : yearMonth * int -> yearMonth
  val addYears : year * int -> year

  val firstStrictlyAfter : t * Weekday.t -> t

  (* Closed interval. *)
  val datesBetween : {min : t, max : t} -> t list

  structure Days :
  sig
    type date = t
    eqtype t
    val fromDate : date -> t
    val toDate : t -> date
    val + : t * int -> t
    val - : t * t -> int
  end
end
