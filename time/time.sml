structure Time :> TIME =
struct
  type t = LargeInt.int
  exception Time
  type localTime = {date : Date.t, time : TimeOfDay.t}

  structure Zone =
  struct
    type t = int
    val utc = 0
    fun fromMinutes n = if n <= ~1440 orelse n >= 1440 then raise Time else n
    fun toMinutes (n : t) = n
  end

  val compare = LargeInt.compare
  fun equal (a : t, b) = a = b

  (* Count seconds from the beginning of the supported calendar. Keep the
     count private so it cannot be mistaken for a Unix timestamp. *)
  val first = Date.date {year = 0, month = Month.Jan, day = 1}
  val last = Date.date {year = 9999, month = Month.Dec, day = 31}
  fun midnight date = LargeInt.fromInt (Date.- (date, first)) * 86400

  (* UTC dates ending in a positive leap second. Update with IERS announcements.
     https://data.iana.org/time-zones/tzdb/leapseconds *)
  val leapDays =
    List.map (fn s => valOf (Date.fromString s))
      ["19720630", "19721231", "19731231", "19741231", "19751231", "19761231",
       "19771231", "19781231", "19791231", "19810630", "19820630", "19830630",
       "19850630", "19871231", "19891231", "19901231", "19920630", "19930630",
       "19940630", "19951231", "19970630", "19981231", "20051231", "20081231",
       "20120630", "20150630", "20161231"]

  (* At each insertion, the extra second follows 23:59:59 and precedes
     the next midnight. The two lists have the same chronological order. *)
  val leaps = ListPair.map (fn (d, i) => midnight d + 86400 + LargeInt.fromInt i)
                (leapDays, List.tabulate (length leapDays, fn i => i))

  fun preceding compare (x, xs) =
    let
      fun loop ([], n) = (n, false)
        | loop (y :: ys, n) =
            (case compare (y, x) of
               LESS => loop (ys, n + 1)
             | EQUAL => (n, true)
             | GREATER => (n, false))
    in
      loop (xs, 0)
    end

  (* Shift minutes separately so the second field can remain 60. *)
  fun shift (date, minutes) =
    (Date.+ (date, minutes div 1440), minutes mod 1440)
    handle Date.Date => raise Time

  fun fromLocal ({date, time}, zone) =
    let
      val m = TimeOfDay.hour time * 60 + TimeOfDay.minute time - Zone.toMinutes zone
      val (day, minute) = shift (date, m)
      val second = TimeOfDay.second time
      val (prior, leapDay) = preceding Date.compare (day, leapDays)
    in
      if second = 60 andalso not (leapDay andalso minute = 1439) then raise Time
      else midnight day + LargeInt.fromInt (minute * 60 + second + prior)
    end

  fun toLocal (instant, zone) =
    let
      val (prior, leap) = preceding compare (instant, leaps)
      val seconds = instant - LargeInt.fromInt (if leap then prior + 1 else prior)
      val day = Date.+ (first, LargeInt.toInt (seconds div 86400))
      val within = LargeInt.toInt (seconds mod 86400)
      val (date, minute) = shift (day, within div 60 + Zone.toMinutes zone)
      val time = TimeOfDay.time {hour = minute div 60, minute = minute mod 60,
                                 second = if leap then 60 else within mod 60}
    in
      {date = date, time = time}
    end

  fun now () =
    let
      val d = StandardDate.fromTimeUniv (Time.now ())
      val jan1 = Date.date {year = StandardDate.year d, month = Month.Jan, day = 1}
      val date = Date.+ (jan1, StandardDate.yearDay d)
      val time = TimeOfDay.time {hour = StandardDate.hour d, minute = StandardDate.minute d,
                                 second = StandardDate.second d}
    in
      fromLocal ({date = date, time = time}, Zone.utc)
    end

  fun localFromString s =
    if size s <> 15 orelse String.sub (s, 8) <> #"T" then NONE
    else
      case (Date.fromStringIso8601Basic (s, 0),
            TimeOfDay.fromString (String.substring (s, 9, 6))) of
        (SOME date, SOME time) => SOME {date = date, time = time}
      | _ => NONE

  fun localToString {date, time} =
    Date.toStringIso8601Basic date ^ "T" ^ TimeOfDay.toStringIso8601Basic time

  fun fromString s =
    if size s <> 16 orelse String.sub (s, 15) <> #"Z" then NONE
    else Option.map (fn fields => fromLocal (fields, Zone.utc))
                    (localFromString (String.substring (s, 0, 15)))
         handle Time => NONE

  fun toString instant = localToString (toLocal (instant, Zone.utc)) ^ "Z"

  val limit = midnight last + 86399 + LargeInt.fromInt (length leaps)
  fun instant + delta =
    if delta < ~instant orelse delta > limit - instant then raise Time
    else LargeInt.+ (instant, delta)
  val op - = LargeInt.-
end
