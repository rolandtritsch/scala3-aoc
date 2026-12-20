package aoc2019.day06

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** The parsed input for Day 06: a map from each orbiting object to the object it orbits. COM is the
  * center of mass and is not a key in this map; its parent is None.
  */
final case class OrbitMap(parent: Map[String, String]):
  /** The set of all known objects (keys and values, plus COM). */
  val objects: Set[String] = parent.keySet ++ parent.values.toSet + "COM"

/** Load and validate Day06 input. */
def readFile(filename: String): ZIO[Any, AocError, OrbitMap] = readResource(filename)(parse)

/** Parse orbital-relationship lines ("AAA)BBB" meaning BBB orbits AAA). */
def parse(filename: String, input: String): Either[AocError, OrbitMap] =
  val lines = input.trim.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    lines.foldLeft[Either[AocError, Map[String, String]]](Right(Map.empty)): (acc, line) =>
      for
        map <- acc
        parts = line.split(raw"\)")
        _ <- Either
          .cond(parts.length == 2, (), AocError.ParseError(filename, s"invalid orbit: $line"))
        orbitee = parts(0).trim
        orbiter = parts(1).trim
        _ <- Either.cond(
          orbitee.nonEmpty && orbiter.nonEmpty,
          (),
          AocError.ParseError(filename, s"empty object name in: $line"),
        )
      yield map + (orbiter -> orbitee)
    .map(OrbitMap(_))
end parse
