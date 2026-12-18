structure Month :> MONTH =
struct
  datatype t = Jan | Feb | Mar | Apr | May | Jun
             | Jul | Aug | Sep | Oct | Nov | Dec

  val all = [Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec]

  fun toInt m =
    case m of
      Jan => 1 | Feb => 2 | Mar => 3 | Apr => 4 | May => 5 | Jun => 6
    | Jul => 7 | Aug => 8 | Sep => 9 | Oct => 10 | Nov => 11 | Dec => 12

  local
    val months = Vector.fromList all
    val names = Vector.fromList ["Jan", "Feb", "Mar", "Apr", "May", "Jun",
                                 "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]
  in
    fun fromInt n =
      if n >= 1 andalso n <= 12 then Vector.sub (months, n - 1)
      else raise Domain
    fun toString m = Vector.sub (names, toInt m - 1)
  end

  fun compare (a, b) = Int.compare (toInt a, toInt b)
  fun shift (m, n) = fromInt ((toInt m - 1 + n mod 12) mod 12 + 1)

  fun fromString s =
    if size s <> 3 then NONE
    else
      let
        val name = String.str (Char.toUpper (String.sub (s, 0))) ^
                   String.map Char.toLower (String.extract (s, 1, NONE))
      in
        List.find (fn m => toString m = name) all
      end
end
