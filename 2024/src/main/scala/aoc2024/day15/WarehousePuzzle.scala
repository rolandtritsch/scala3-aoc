package aoc2024.day15

import aoc2024.util.AocError

/** A validated warehouse map and its ordered robot movement list. */
final case class WarehousePuzzle(warehouse: Warehouse, moves: Seq[Direction])

/** Parse the warehouse map and move list, validating every line and tile. */
def parse(filename: String, input: String): Either[AocError, WarehousePuzzle] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      (mapLines, moveText) <- splitSections(filename, lines)
      warehouse <- parseMap(filename, mapLines)
      moves <- parseMoves(filename, moveText)
    yield WarehousePuzzle(warehouse, moves)
end parse

/** Split the input at the first blank line into map rows and concatenated moves. */
private def splitSections(
    filename: String,
    lines: Seq[String],
): Either[AocError, (Seq[String], String)] =
  val separator = lines.indexWhere(_.isEmpty)
  if separator < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between the map and the moves"))
  else if separator == 0 then Left(AocError.ParseError(filename, "line 1: empty map row"))
  else Right((lines.take(separator), lines.drop(separator + 1).mkString))
end splitSections

/** Parse a rectangular map and require exactly one robot marker. */
private def parseMap(filename: String, lines: Seq[String]): Either[AocError, Warehouse] =
  val width = lines.headOption.map(_.length).getOrElse(0)
  if width == 0 then Left(AocError.ParseError(filename, "line 1: empty map row"))
  else
    lines.zipWithIndex.find((line, _) => line.length != width) match
      case Some((line, index)) => Left(AocError.ParseError(
          filename,
          s"line ${index + 1}: row width ${line.length} does not match $width",
        ))
      case None =>
        for
          scan <- scanMap(filename, lines)
          robot <- uniqueRobot(filename, scan.robots)
        yield Warehouse(width, lines.length, scan.walls, scan.boxes, robot)
end parseMap

/** Collect wall, box, and robot positions from every map row, rejecting bad characters. */
private def scanMap(filename: String, lines: Seq[String]): Either[AocError, MapScan] =
  val initial = MapScan(Set.empty, Set.empty, Seq.empty)
  lines.zipWithIndex.foldLeft[Either[AocError, MapScan]](Right(initial)) {
    case (acc, (line, row)) => acc.flatMap(scan =>
        line.zipWithIndex.foldLeft[Either[AocError, MapScan]](Right(scan)) {
          case (rowAcc, (char, col)) => rowAcc
              .flatMap(current => appendTile(filename, row, col, char, current))
        }
      )
  }
end scanMap

/** Add one map character to a scan, or report the invalid character with its position. */
private def appendTile(
    filename: String,
    row: Int,
    col: Int,
    char: Char,
    scan: MapScan,
): Either[AocError, MapScan] =
  val position = Position(row, col)
  char match
    case '#' => Right(scan.copy(walls = scan.walls + position))
    case 'O' => Right(scan.copy(boxes = scan.boxes + position))
    case '.' => Right(scan)
    case '@' => Right(scan.copy(robots = scan.robots :+ position))
    case _   => Left(AocError.ParseError(
        filename,
        s"line ${row + 1}: invalid map character '$char' at column ${col + 1}",
      ))
end appendTile

/** Require exactly one robot marker and return its position. */
private def uniqueRobot(filename: String, robots: Seq[Position]): Either[AocError, Position] =
  robots match
    case Seq(robot) => Right(robot)
    case Seq()      => Left(AocError.ParseError(filename, "expected a robot '@'"))
    case _          => Left(AocError.ParseError(filename, "expected exactly one robot '@'"))

/** Parse the concatenated movement characters, ignoring the line breaks between them. */
private def parseMoves(filename: String, moveText: String): Either[AocError, Seq[Direction]] =
  moveText.zipWithIndex.foldLeft[Either[AocError, Seq[Direction]]](Right(Seq.empty)) {
    case (acc, (char, index)) => acc.flatMap(moves =>
        directionOf(char) match
          case Some(direction) => Right(moves :+ direction)
          case None            => Left(
              AocError.ParseError(filename, s"invalid move '$char' at move character ${index + 1}")
            )
      )
  }
end parseMoves

/** Translate one movement character into a direction, or `None` when invalid. */
private def directionOf(char: Char): Option[Direction] = PartialFunction.condOpt(char) {
  case '^' => Direction.Up
  case 'v' => Direction.Down
  case '<' => Direction.Left
  case '>' => Direction.Right
}
end directionOf
