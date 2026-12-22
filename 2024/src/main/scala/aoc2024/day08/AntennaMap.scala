package aoc2024.day08

import aoc2024.util.AocError

/** A validated rectangular map with the positions of all antennas. */
final case class AntennaMap(rows: Int, cols: Int, antennas: Seq[Antenna])

/** Whether a position lies inside the map bounds. */
def inBounds(map: AntennaMap, position: Position): Boolean = position.row >= 0 &&
  position.row < map.rows && position.col >= 0 && position.col < map.cols

/** Parse a rectangular antenna map into validated bounds and antennas. */
def parse(filename: String, input: String): Either[AocError, AntennaMap] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty || lines.forall(_.isEmpty) then
    Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    val width = lines.headOption.map(_.length).getOrElse(0)
    if width == 0 then Left(AocError.ParseError(filename, "line 1: empty map row"))
    else
      for
        _ <- validateWidth(filename, width, lines)
        antennas <- parseAntennas(filename, lines)
      yield AntennaMap(lines.length, width, antennas)
end parse

/** Require every map row to have the same non-zero width. */
private def validateWidth(
    filename: String,
    width: Int,
    lines: Seq[String],
): Either[AocError, Unit] = lines.zipWithIndex.find((line, _) => line.length != width) match
  case Some((line, index)) => Left(
      AocError
        .ParseError(filename, s"line ${index + 1}: row width ${line.length} does not match $width")
    )
  case None => Right(())
end validateWidth

/** Parse every row, preserving the first error encountered. */
private def parseAntennas(filename: String, lines: Seq[String]): Either[AocError, Seq[Antenna]] =
  lines.zipWithIndex.foldLeft[Either[AocError, Seq[Antenna]]](Right(Seq.empty)) {
    case (acc, (line, row)) => acc
        .flatMap(antennas => parseRow(filename, row, line).map(antennas ++ _))
  }

/** Parse one row into antennas, reporting the first invalid character. */
private def parseRow(filename: String, row: Int, line: String): Either[AocError, Seq[Antenna]] =
  line.zipWithIndex.foldLeft[Either[AocError, Seq[Antenna]]](Right(Seq.empty)) {
    case (acc, (char, col)) => acc.flatMap { antennas =>
        if char == '.' then Right(antennas)
        else
          Frequency.fromChar(char) match
            case Some(frequency) => Right(antennas :+ Antenna(Position(row, col), frequency))
            case None            => Left(AocError.ParseError(
                filename,
                s"line ${row + 1}: invalid map character '$char' at column ${col + 1}",
              ))
      }
  }
end parseRow
