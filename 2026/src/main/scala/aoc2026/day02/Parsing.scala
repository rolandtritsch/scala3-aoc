package aoc2026.day02

import aoc2026.util.AocError

/** Parse a robot program into its ordered sequence of waypoint-color instructions. */
def parse(filename: String, input: String): Either[AocError, Seq[WaypointColor]] =
  val characters = input.filterNot(_.isWhitespace)
  if characters.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one instruction"))
  else
    characters.zipWithIndex.foldLeft[Either[AocError, Seq[WaypointColor]]](Right(Vector.empty)) {
      case (acc, (character, index)) => acc.flatMap(instructions =>
          parseColor(filename, index + 1, character).map(instructions :+ _)
        )
    }
end parse

/** Parse one instruction character as a waypoint color. */
private def parseColor(
    filename: String,
    position: Int,
    character: Char,
): Either[AocError, WaypointColor] = waypointColor(character)
  .toRight(AocError.ParseError(filename, s"position $position: unknown color: $character"))
end parseColor
