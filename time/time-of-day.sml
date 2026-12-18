structure TimeOfDay :> TIME_OF_DAY =
struct
  type t = Word.word
  exception TimeOfDay

  (* The 5/6/6-bit fields preserve clock order and keep a leap second
     distinct from the next minute. The largest value is 0x17EFC. *)
  val () = if Word.wordSize >= 17 then () else raise Fail "TimeOfDay requires 17-bit words"

  fun time {hour, minute, second} =
    if hour < 0 orelse hour > 23 orelse minute < 0 orelse minute > 59
       orelse second < 0 orelse second > 60
    then raise TimeOfDay
    else Word.orb (Word.<< (Word.fromInt hour, 0w12),
                   Word.orb (Word.<< (Word.fromInt minute, 0w6), Word.fromInt second))

  fun hour t = Word.toInt (Word.>> (t, 0w12))
  fun minute t = Word.toInt (Word.andb (Word.>> (t, 0w6), 0wx3F))
  fun second t = Word.toInt (Word.andb (t, 0wx3F))
  val compare = Word.compare
  fun equal (a : t, b) = a = b

  fun two n = StringCvt.padLeft #"0" 2 (Int.toString n)
  fun format sep t =
    String.concat [two (hour t), sep, two (minute t), sep, two (second t)]
  val toString = format ":"
  val toStringIso8601Basic = format ""

  fun pair (s, i) =
    let
      fun digit j =
        let val n = Char.ord (String.sub (s, j)) - Char.ord #"0"
        in if n < 0 orelse n > 9 then raise TimeOfDay else n end
    in
      10 * digit i + digit (i + 1)
    end

  fun basic s = time {hour = pair (s, 0), minute = pair (s, 2), second = pair (s, 4)}

  fun fromString s =
    let
      fun colon i = String.sub (s, i) = #":"
      fun extended ss = time {hour = pair (s, 0), minute = pair (s, 3), second = ss}
    in
      case size s of
        5 => if colon 2 then SOME (extended 0) else NONE
      | 6 => SOME (basic s)
      | 8 => if colon 2 andalso colon 5 then SOME (extended (pair (s, 6))) else NONE
      | _ => NONE
    end
    handle TimeOfDay => NONE
end
