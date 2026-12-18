structure Date :> DATE =
struct
  (* Phantom parameters cost no space. Zero is reserved for an absent
     month or day. The year field is always present, including year 0000. *)
  type known = unit
  type missing = unit
  type ('month, 'day) date = Word.word
  type year = (missing, missing) date
  type yearMonth = (known, missing) date
  type t = (known, known) date
  exception Date

  (* 9999-12-31 = 0x270F0C1F, requiring 30 payload bits. *)
  val () = if Word.wordSize >= 30 then () else raise Fail "Date requires 30-bit words"

  fun pack (y, m, d) =
    Word.orb (Word.<< (Word.fromInt y, 0w16),
              Word.orb (Word.<< (Word.fromInt m, 0w8), Word.fromInt d))

  fun year date = Word.toInt (Word.>> (date, 0w16))
  fun monthNumber date = Word.toInt (Word.andb (Word.>> (date, 0w8), 0wxFF))
  fun month date = Month.fromInt (monthNumber date)
  fun day date = Word.toInt (Word.andb (date, 0wxFF))
  val compare = Word.compare
  fun equal (a : t, b) = a = b

  fun isLeapYear y =
    y mod 4 = 0 andalso (y mod 100 <> 0 orelse y mod 400 = 0)

  fun daysInMonth {year, month} =
    case month of
      Month.Feb => if isLeapYear year then 29 else 28
    | Month.Apr => 30 | Month.Jun => 30 | Month.Sep => 30 | Month.Nov => 30
    | _ => 31

  fun checkedYear y = if y < 0 orelse y > 9999 then raise Date else y
  fun fromYear y = pack (checkedYear y, 0, 0)
  fun fromYearMonth {year, month} = pack (checkedYear year, Month.toInt month, 0)

  fun date {year, month, day} =
    if day < 1 orelse day > daysInMonth {year = year, month = month}
    then raise Date
    else pack (checkedYear year, Month.toInt month, day)

  fun bounds d =
    if day d <> 0 then {min = d, max = d}
    else
      let val y = year d
          val m = monthNumber d
      in
        if m = 0 then {min = pack (y, 1, 1), max = pack (y, 12, 31)}
        else {min = pack (y, m, 1),
              max = pack (y, m, daysInMonth {year = y, month = month d})}
      end

  fun pad width n = StringCvt.padLeft #"0" width (Int.toString n)
  fun toString date =
    let val y = pad 4 (year date)
        val m = monthNumber date
        val d = day date
    in
      if m = 0 then y
      else if d = 0 then y ^ "-" ^ pad 2 m
      else String.concat [y, "-", pad 2 m, "-", pad 2 d]
    end
  fun toStringIso8601Basic date =
    String.concat [pad 4 (year date), pad 2 (monthNumber date), pad 2 (day date)]

  fun decimal (s, start, count) =
    let
      fun loop (i, acc) =
        if i = start + count then acc
        else
          let val digit = Char.ord (String.sub (s, i)) - Char.ord #"0"
          in
            if digit < 0 orelse digit > 9 then raise Date
            else loop (i + 1, acc * 10 + digit)
          end
    in
      loop (start, 0)
    end

  fun fromStringIso8601Basic (s, pos) =
    if pos < 0 orelse pos > size s - 8 then NONE
    else
      SOME (date {year = decimal (s, pos, 4),
                  month = Month.fromInt (decimal (s, pos + 4, 2)),
                  day = decimal (s, pos + 6, 2)})
      handle Date => NONE | Domain => NONE

  fun shortNumber field =
    if size field = 1 orelse size field = 2 then decimal (field, 0, size field)
    else raise Date

  fun parseSeparated (s, sep) =
    let
      fun make (y, m, d) =
        if size y = 4 then date {year = decimal (y, 0, 4), month = m, day = shortNumber d}
        else raise Date
    in
      case String.fields (fn c => c = sep) s of
        [a, b, c] =>
          if sep = #" " then Option.map (fn m => make (c, m, a)) (Month.fromString b)
          else SOME (make (a, Month.fromInt (shortNumber b), c))
      | _ => NONE
    end
    handle Date => NONE | Domain => NONE

  fun trim input =
    Substring.dropr Char.isSpace (Substring.dropl Char.isSpace (Substring.full input))

  fun parseFull trimmed =
    let
      val len = Substring.size trimmed
    in
      if len < 8 orelse len > 11 then NONE
      else
        let val s = Substring.string trimmed
        in
          case String.sub (s, 4) of
            #"-" => parseSeparated (s, #"-")
          | #"/" => parseSeparated (s, #"/")
          | _ => if len = 8 then fromStringIso8601Basic (s, 0) else parseSeparated (s, #" ")
        end
    end

  fun fromString input = parseFull (trim input)

  datatype partial = Year of year | YearMonth of yearMonth | Full of t

  fun partialFromString input =
    let
      val trimmed = trim input
      val len = Substring.size trimmed
    in
      if len = 4 then SOME (Year (fromYear (decimal (Substring.string trimmed, 0, 4))))
      else if len = 6 orelse len = 7 then
        let val s = Substring.string trimmed
            val sep = String.sub (s, 4)
        in
          if sep = #"-" orelse sep = #"/" then
            SOME (YearMonth (fromYearMonth {year = decimal (s, 0, 4),
                                            month = Month.fromInt (decimal (s, 5, len - 5))}))
          else NONE
        end
      else Option.map Full (parseFull trimmed)
    end
    handle Date => NONE | Domain => NONE

  fun partialToString (Year y) = toString y
    | partialToString (YearMonth ym) = toString ym
    | partialToString (Full d) = toString d

  (* We use 2000-03-01 as day zero. Starting the year in March puts
     February 29 last, so monthStart works for both common and leap years.
     The Gregorian calendar repeats every 400 years (146097 days).
     Since 2000 is a multiple of 400, subtracting it preserves the leap
     year rules and keeps modern dates close to zero. SML's div and mod
     put earlier dates in the correct cycle even for negative offsets.

     See Howard Hinnant's discussion of March-based years and eras:
     https://howardhinnant.github.io/date_algorithms.html#days_from_civil *)
  val baseYear = 2000
  fun marchFirst y = 365 * y + y div 4 - y div 100 + y div 400
  fun monthStart i = (153 * i + 2) div 5

  structure Days =
  struct
    type date = t
    type t = int

    fun fromDate date =
      let
        val i = (monthNumber date + 9) mod 12
        val y = year date - baseYear - i div 10
      in
        marchFirst y + monthStart i + day date - 1
      end

    val first = fromDate (pack (0, 1, 1))
    val last = fromDate (pack (9999, 12, 31))

    fun toDate n =
      let
        (* Within a 400-year cycle, ignoring leap days overestimates
           the year by at most one. All intermediates fit a 31-bit int. *)
        val cycle = n div 146097
        val within = n mod 146097
        val estimate = within div 365
        val y = if marchFirst estimate > within then estimate - 1 else estimate
        val ordinal = within - marchFirst y
        val i = (5 * ordinal + 2) div 153
      in
        pack (baseYear + cycle * 400 + y + i div 10,
              (i + 2) mod 12 + 1, ordinal - monthStart i + 1)
      end

    fun n + delta =
      if delta < first - n orelse delta > last - n then raise Date
      else Int.+ (n, delta)

    val op - = Int.-
  end

  fun addMonths (ym, n) =
    let
      val base = year ym * 12 + monthNumber ym - 1
      val index = if n < ~base orelse n >= 120000 - base then raise Date
                  else base + n
    in
      pack (index div 12, index mod 12 + 1, 0)
    end

  fun addYears (y, n) =
    if n < ~9999 orelse n > 9999 then raise Date else fromYear (year y + n)

  (* Day zero is Wednesday. ISO week one contains January 4. *)
  fun weekDay date = Weekday.fromInt ((Days.fromDate date + 3) mod 7)
  fun januaryFirst y = marchFirst (y - baseYear - 1) + monthStart 10
  fun ordinalDate date = Days.fromDate date - januaryFirst (year date) + 1
  fun weekOne y =
    let val jan4 = januaryFirst y + 3
    in jan4 - (jan4 + 2) mod 7 end

  fun weekNumberAndYear date =
    let
      val n = Days.fromDate date
      val y = year date
      val isoYear = if n < weekOne y then y - 1
                    else if n >= weekOne (y + 1) then y + 1
                    else y
    in
      ((n - weekOne isoYear) div 7 + 1, isoYear)
    end

  fun weekNumber date = #1 (weekNumberAndYear date)
  fun date + n = Days.toDate (Days.+ (Days.fromDate date, n))

  fun firstStrictlyAfter (date, target) =
    let val delta = (Weekday.toInt target - Weekday.toInt (weekDay date)) mod 7
    in date + (if delta = 0 then 7 else delta) end

  fun datesBetween {min, max} =
    let
      fun loop (d, acc) =
        if d = min then d :: acc else loop (d + ~1, d :: acc)
    in
      if compare (min, max) = GREATER then [] else loop (max, [])
    end

  fun a - b = Days.- (Days.fromDate a, Days.fromDate b)
end
