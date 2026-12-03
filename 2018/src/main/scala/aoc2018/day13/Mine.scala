package aoc2018.day13

import aoc2018.util.AocError

/** A parsed track network together with the carts currently on it. */
final case class Mine(tracks: Map[Pos, Track], carts: Seq[Cart])

/** Parse the textual track map into its track segments and carts.
  *
  * The input is a grid in which every non-space character is a piece of track (`|`, `-`, `/`, `\`,
  * `+`) or a cart glyph (`^`, `v`, `<`, `>`). The cart glyph also identifies the track underneath
  * it: `^`/`v` always sit on a vertical segment and `<`/`>` on a horizontal one. Rows may have
  * different lengths, matching their own trailing track only; leading and interior space is
  * meaningful and never treated as track. Any other non-space character is rejected. Carts are
  * returned in reading order so that the ordered tick step is derived directly from their sequence
  * position.
  */
def parse(filename: String, input: String): Either[AocError, Mine] =
  val rows = input.split("\n", -1).toSeq match
    case rows if rows.nonEmpty && rows.last.nonEmpty => rows
    case rows                                        => rows.dropRight(1)
  if rows.isEmpty || rows.forall(_.forall(_ == ' ')) then
    Left(AocError.ParseError(filename, "expected a track map"))
  else
    val cells = rows.zipWithIndex.flatMap { case (row, y) =>
      row.zipWithIndex.map { case (char, x) => (char, Pos(x, y)) }
    }
    cells.find((char, _) => !recognisedSymbol(char)) match
      case Some((char, pos)) =>
        Left(AocError.ParseError(filename, s"line ${pos.y + 1}: unknown symbol '$char'"))
      case None =>
        val tracks = cells.flatMap { case (char, pos) => trackAt(char).map(pos -> _) }.toMap
        val carts = cells.flatMap { case (char, pos) =>
          cartDirection(char).map(dir => Cart(pos, dir, 0))
        }
        if carts.nonEmpty then Right(Mine(tracks, carts))
        else Left(AocError.ParseError(filename, "expected at least one cart"))
end parse

private val trackByChar: Map[Char, Track] = Map(
  '-' -> Track.Horizontal,
  '|' -> Track.Vertical,
  '/' -> Track.CurveSlash,
  '\\' -> Track.CurveBackslash,
  '+' -> Track.Intersection,
  '^' -> Track.Vertical,
  'v' -> Track.Vertical,
  '<' -> Track.Horizontal,
  '>' -> Track.Horizontal,
)

private val directionByChar: Map[Char, Direction] =
  Map('^' -> Direction.Up, 'v' -> Direction.Down, '<' -> Direction.Left, '>' -> Direction.Right)

private def recognisedSymbol(char: Char): Boolean = char == ' ' || trackByChar.contains(char) ||
  directionByChar.contains(char)

private def trackAt(char: Char): Option[Track] = trackByChar.get(char)

private def cartDirection(char: Char): Option[Direction] = directionByChar.get(char)
