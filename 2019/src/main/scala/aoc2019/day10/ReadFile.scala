package aoc2019.day10

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** An (x, y) position on the map where x is the column from the left and y is the row from the top.
  */
final case class Position(x: Int, y: Int)

/** The map of asteroid positions. */
final case class AsteroidMap(asteroids: Seq[Position])

/** Load and validate Day10 input. */
def readFile(filename: String): ZIO[Any, AocError, AsteroidMap] = readResource(filename)(parse)

/** Parse the character grid into a set of asteroid positions. */
def parse(filename: String, input: String): Either[AocError, AsteroidMap] =
  val lines = input.trim.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    val entries: Seq[Either[AocError, Option[Position]]] = lines.zipWithIndex.flatMap { (line, y) =>
      line.zipWithIndex.map { (ch, x) =>
        if ch == '#' then Right(Some(Position(x, y)))
        else if ch == '.' then Right(None)
        else Left(AocError.ParseError(filename, s"unexpected character '$ch' at ($x, $y)"))
      }
    }
    val (errors, options) = entries.partitionMap(identity)
    if errors.nonEmpty then Left(errors.head) else Right(AsteroidMap(options.flatten))
end parse
