package aoc2026.day02

/** The six colors of the repeating waypoint pattern, in pattern order. */
enum WaypointColor:
  case Red, Orange, Yellow, Green, Blue, Violet
end WaypointColor

/** Program symbol for each waypoint color. */
private val colorSymbols: Map[Char, WaypointColor] = Map(
  'r' -> WaypointColor.Red,
  'o' -> WaypointColor.Orange,
  'y' -> WaypointColor.Yellow,
  'g' -> WaypointColor.Green,
  'b' -> WaypointColor.Blue,
  'v' -> WaypointColor.Violet,
)

/** The color represented by a single-letter program symbol, or `None` if unrecognized. */
def waypointColor(symbol: Char): Option[WaypointColor] = colorSymbols.get(symbol)

/** Distance from a waypoint of `from` color to the very next waypoint of `to` color. */
def distanceToNext(from: WaypointColor, to: WaypointColor): Int =
  val colors = WaypointColor.values.length
  val forward = (to.ordinal - from.ordinal + colors) % colors
  if forward == 0 then colors else forward
