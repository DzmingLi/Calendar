structure Weekday :> WEEKDAY =
struct
  datatype t = Mon | Tue | Wed | Thu | Fri | Sat | Sun

  fun toInt d =
    case d of
      Sun => 0 | Mon => 1 | Tue => 2 | Wed => 3 | Thu => 4 | Fri => 5 | Sat => 6

  fun fromInt n =
    case n of
      0 => Sun | 1 => Mon | 2 => Tue | 3 => Wed | 4 => Thu | 5 => Fri | 6 => Sat
    | _ => raise Domain

  fun compare (a, b) = Int.compare (toInt a, toInt b)
  fun iso8601WeekdayNumber Sun = 7
    | iso8601WeekdayNumber d = toInt d
  fun shift (d, n) = fromInt ((toInt d + n mod 7) mod 7)
  fun toString d =
    case d of
      Sun => "SUN" | Mon => "MON" | Tue => "TUE" | Wed => "WED"
    | Thu => "THU" | Fri => "FRI" | Sat => "SAT"
end
