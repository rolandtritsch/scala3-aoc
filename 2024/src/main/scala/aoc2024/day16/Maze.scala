package aoc2024.day16

import scala.annotation.tailrec

import aoc2024.util.AocError

/** Validated Day16 maze: the grid bounds, walls, and unique start and end positions. */
final case class Maze(width: Int, height: Int, walls: Set[Position], start: Position, end: Position)

/** Whether `position` lies inside the maze bounds. */
def inBounds(maze: Maze, position: Position): Boolean = position.row >= 0 &&
  position.row < maze.height && position.col >= 0 && position.col < maze.width

/** Whether `position` lies inside the maze bounds and is not a wall. */
def isOpen(maze: Maze, position: Position): Boolean = inBounds(maze, position) &&
  !maze.walls.contains(position)

/** Parse the maze, requiring a non-empty rectangle with one start, one end, and an open path. */
def parse(filename: String, input: String): Either[AocError, Maze] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty map"))
  else
    for
      width <- validateWidth(filename, lines)
      scan <- scanMaze(filename, lines)
      endpoints <- uniqueEndpoints(filename, scan)
      (start, end) = endpoints
      maze = Maze(width, lines.length, scan.walls, start, end)
      _ <- validateConnected(filename, maze)
    yield maze
end parse

/** Require every map row to have the same non-zero width. */
private def validateWidth(filename: String, lines: Seq[String]): Either[AocError, Int] =
  val width = lines.headOption.map(_.length).getOrElse(0)
  if width == 0 then Left(AocError.ParseError(filename, "line 1: empty map row"))
  else
    lines.zipWithIndex.find((line, _) => line.length != width) match
      case Some((line, index)) => Left(AocError.ParseError(
          filename,
          s"line ${index + 1}: row width ${line.length} does not match $width",
        ))
      case None => Right(width)
end validateWidth

/** Scan every map character, collecting walls and start and end markers. */
private def scanMaze(filename: String, lines: Seq[String]): Either[AocError, MapScan] =
  val initial = MapScan(Set.empty, Seq.empty, Seq.empty)
  lines.zipWithIndex.foldLeft[Either[AocError, MapScan]](Right(initial)) {
    case (acc, (line, row)) => acc.flatMap(scan =>
        line.zipWithIndex.foldLeft[Either[AocError, MapScan]](Right(scan)) {
          case (rowAcc, (char, col)) => rowAcc
              .flatMap(current => appendTile(filename, row, col, char, current))
        }
      )
  }
end scanMaze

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
    case '.' => Right(scan)
    case 'S' => Right(scan.copy(starts = scan.starts :+ position))
    case 'E' => Right(scan.copy(ends = scan.ends :+ position))
    case _   => Left(AocError.ParseError(
        filename,
        s"line ${row + 1}: invalid map character '$char' at column ${col + 1}",
      ))
end appendTile

/** Require exactly one start marker and one end marker. */
private def uniqueEndpoints(
    filename: String,
    scan: MapScan,
): Either[AocError, (Position, Position)] = (scan.starts, scan.ends) match
  case (Seq(start), Seq(end)) => Right((start, end))
  case (Seq(), _)             => Left(AocError.ParseError(filename, "expected a start 'S'"))
  case (_, Seq())             => Left(AocError.ParseError(filename, "expected an end 'E'"))
  case _ => Left(AocError.ParseError(filename, "expected exactly one start 'S' and one end 'E'"))
end uniqueEndpoints

/** Require an open-tile path from the start to the end. */
private def validateConnected(filename: String, maze: Maze): Either[AocError, Maze] =
  if reachesEnd(maze, Seq(maze.start), Set(maze.start)) then Right(maze)
  else Left(AocError.ParseError(filename, "no open path from S to E"))

/** Breadth-first search over open tiles checking whether the end is reachable. */
@tailrec
private def reachesEnd(maze: Maze, frontier: Seq[Position], visited: Set[Position]): Boolean =
  if frontier.contains(maze.end) then true
  else if frontier.isEmpty then false
  else
    val next = frontier.flatMap(position => openNeighbors(maze, position))
      .filterNot(visited.contains).distinct
    reachesEnd(maze, next, visited ++ next)
end reachesEnd

/** The in-bounds open neighbors of a position. */
private def openNeighbors(maze: Maze, position: Position): Seq[Position] = Direction.values.toSeq
  .map(direction => step(position, direction)).filter(candidate => isOpen(maze, candidate))
