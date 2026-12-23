package aoc2026.day10

import aoc2026.util.AocError

/** Parse the blank-line-separated robot regions, validating every row and tile. */
def parse(filename: String, input: String): Either[AocError, Seq[Region]] =
  val regions = splitRegions(input.linesIterator.toVector)
  if regions.isEmpty then Left(AocError.ParseError(filename, "expected at least one robot region"))
  else
    regions.zipWithIndex.foldLeft[Either[AocError, Vector[Region]]](Right(Vector.empty)) {
      case (acc, (rows, index)) => acc
          .flatMap(parsed => parseRegion(filename, index + 1, rows).map(parsed :+ _))
    }.map(_.toSeq)
end parse

/** Split lines on blank lines, keeping each row's one-based source line number. */
private def splitRegions(lines: Vector[String]): Vector[Vector[(String, Int)]] =
  val (completed, current) = lines.zipWithIndex
    .foldLeft((Vector.empty[Vector[(String, Int)]], Vector.empty[(String, Int)])) {
      case ((done, active), (line, index)) =>
        val trimmed = line.trim
        if trimmed.isEmpty then
          if active.isEmpty then (done, active) else (done :+ active, Vector.empty)
        else (done, active :+ (trimmed, index + 1))
    }
  if current.isEmpty then completed else completed :+ current
end splitRegions

/** Parse one region's rows into tiles, recording robot and shelter positions. */
private def parseRegion(
    filename: String,
    regionNumber: Int,
    rows: Vector[(String, Int)],
): Either[AocError, Region] = rows.headOption match
  case None => Left(AocError.ParseError(filename, s"region $regionNumber has no rows"))
  case Some((firstLine, _)) =>
    val width = firstLine.length
    rows
      .collectFirst { case (line, lineNumber) if line.length != width => (line, lineNumber) } match
      case Some((line, lineNumber)) => Left(AocError.ParseError(
          filename,
          s"region $regionNumber line $lineNumber: row width ${line.length}, expected $width",
        ))
      case None =>
        val empty = (Vector.empty[Vector[Tile]], Vector.empty[Position], Vector.empty[Position])
        rows.zipWithIndex
          .foldLeft[Either[AocError, (Vector[Vector[Tile]], Vector[Position], Vector[Position])]](
            Right(empty)
          ) { case (acc, ((line, lineNumber), rowIndex)) =>
            acc.flatMap { case (tiles, robots, shelters) =>
              parseRow(filename, line, lineNumber, rowIndex).map {
                case (row, rowRobots, rowShelters) =>
                  (tiles :+ row, robots ++ rowRobots, shelters ++ rowShelters)
              }
            }
          }.flatMap { case (tiles, robots, shelters) =>
            if robots.length != shelters.length then
              Left(AocError.ValidationError(s"region $regionNumber has ${robots
                  .length} robots and ${shelters.length} shelters"))
            else Right(Region(tiles, robots, shelters))
          }
end parseRegion

/** Parse one input row into tiles plus its robot and shelter positions. */
private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
    rowIndex: Int,
): Either[AocError, (Vector[Tile], Vector[Position], Vector[Position])] = line.zipWithIndex
  .foldLeft[Either[AocError, (Vector[Tile], Vector[Position], Vector[Position])]](Right(
    (Vector.empty, Vector.empty, Vector.empty)
  )) { case (acc, (char, columnIndex)) =>
    acc.flatMap { case (tiles, robots, shelters) =>
      parseTile(filename, char, lineNumber, columnIndex + 1).map { tile =>
        val position = Position(rowIndex, columnIndex)
        tile match
          case Tile.Robot   => (tiles :+ tile, robots :+ position, shelters)
          case Tile.Shelter => (tiles :+ tile, robots, shelters :+ position)
          case _            => (tiles :+ tile, robots, shelters)
      }
    }
  }
end parseRow

/** Translate one input character into its tile. */
private def parseTile(
    filename: String,
    char: Char,
    lineNumber: Int,
    column: Int,
): Either[AocError, Tile] = char match
  case '#'   => Right(Tile.Crystal)
  case '.'   => Right(Tile.Path)
  case '@'   => Right(Tile.Robot)
  case 'S'   => Right(Tile.Shelter)
  case other =>
    Left(AocError.ParseError(filename, s"line $lineNumber column $column: unknown tile '$other'"))
end parseTile
