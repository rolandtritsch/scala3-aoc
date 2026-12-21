package aoc2023.day10

import scala.annotation.tailrec

import aoc2023.util.AocError

/** Parse, validate, and trace the main loop of the pipe maze from raw input. */
def parse(filename: String, input: String): Either[AocError, Maze] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    tiles <- parseTiles(filename, grid)
    start <- findStart(filename, tiles)
    loop <- traceLoop(filename, tiles, start)
  yield Maze(grid.length, grid.headOption.fold(0)(_.length), tiles, loop)
end parse

/** Reject empty and ragged layouts. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a pipe maze"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "maze rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every maze row must have the same length"))
      else Right(lines)
end validateShape

/** Translate every character into its pipe. */
private def parseTiles(filename: String, grid: Seq[String]): Either[AocError, Map[Position, Pipe]] =
  grid.zipWithIndex.foldLeft[Either[AocError, Map[Position, Pipe]]](Right(Map.empty)) {
    case (result, (line, row)) => line.zipWithIndex
        .foldLeft(result) { case (tiles, (char, column)) =>
          for
            acc <- tiles
            pipe <- parsePipe(filename, row, column, char)
          yield acc.updated(Position(row, column), pipe)
        }
  }
end parseTiles

/** Translate one layout character into a pipe. */
private def parsePipe(filename: String, row: Int, column: Int, char: Char): Either[AocError, Pipe] =
  char match
    case '|' => Right(Pipe.Vertical)
    case '-' => Right(Pipe.Horizontal)
    case 'L' => Right(Pipe.NorthEast)
    case 'J' => Right(Pipe.NorthWest)
    case '7' => Right(Pipe.SouthWest)
    case 'F' => Right(Pipe.SouthEast)
    case '.' => Right(Pipe.Ground)
    case 'S' => Right(Pipe.Start)
    case _   => Left(
        AocError
          .ParseError(filename, s"row ${row + 1}, column ${column + 1}: invalid character '$char'")
      )
end parsePipe

/** Locate the single start tile S. */
private def findStart(filename: String, tiles: Map[Position, Pipe]): Either[AocError, Position] =
  val starts = tiles.collect { case (position, Pipe.Start) => position }.toSeq
  starts match
    case Seq(single) => Right(single)
    case Seq()       => Left(AocError.ValidationError(s"$filename: maze has no start tile S"))
    case many        =>
      Left(AocError.ValidationError(s"$filename: maze has ${many.size} start tiles, expected one"))
end findStart

/** Trace the single loop from S, returning its tiles in traversal order including S once. */
private def traceLoop(
    filename: String,
    tiles: Map[Position, Pipe],
    start: Position,
): Either[AocError, Seq[Position]] =
  val exits = connectingDirections(tiles, start)
  exits match
    case Seq(first, _) =>
      walkLoop(filename, tiles, start, step(start, first), first, List(start), Set(start))
    case _ =>
      Left(AocError.ValidationError(s"$filename: start tile S must connect to exactly two pipes"))
end traceLoop

/** Directions leaving `position` whose neighbour connects back toward it. */
private def connectingDirections(tiles: Map[Position, Pipe], position: Position): Seq[Direction] =
  Direction.values.toSeq.filter { direction =>
    tiles.get(step(position, direction)).exists(pipe => connects(pipe, opposite(direction)))
  }

/** Follow the loop tile by tile until it returns to S. */
@tailrec
private def walkLoop(
    filename: String,
    tiles: Map[Position, Pipe],
    start: Position,
    current: Position,
    arrival: Direction,
    visited: List[Position],
    seen: Set[Position],
): Either[AocError, Seq[Position]] =
  if current == start then Right(visited.reverse)
  else if seen.contains(current) then
    Left(AocError.ValidationError(s"$filename: loop revisits $current before returning to S"))
  else
    tiles.get(current) match
      case None => Left(AocError.ValidationError(s"$filename: loop leaves the maze at $current"))
      case Some(pipe) =>
        val backwards = opposite(arrival)
        if !connects(pipe, backwards) then
          Left(AocError.ValidationError(s"$filename: pipe at $current does not connect back"))
        else
          connections(pipe).toSeq.filter(_ != backwards) match
            case Seq(nextDirection) =>
              val next = step(current, nextDirection)
              if next != start && !tiles.get(next)
                  .exists(nextPipe => connects(nextPipe, opposite(nextDirection)))
              then
                Left(
                  AocError.ValidationError(s"$filename: pipe at $current leads to $next and stops")
                )
              else
                walkLoop(
                  filename,
                  tiles,
                  start,
                  next,
                  nextDirection,
                  current :: visited,
                  seen + current,
                )
            case _ => Left(
                AocError.ValidationError(s"$filename: pipe at $current has no onward connection")
              )
end walkLoop
