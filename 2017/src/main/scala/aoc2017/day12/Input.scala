package aoc2017.day12

import aoc2017.util.AocError

final case class Input(programs: Map[Int, Program])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one program"))
  else
    lines.foldLeft[Either[AocError, Map[Int, Program]]](Right(Map.empty)) { (acc, line) =>
      for
        map <- acc
        program <- parseLine(filename, line)
      yield map + (program.id -> program)
    }.map(Input.apply)

end parse

private def parseLine(filename: String, line: String): Either[AocError, Program] =
  val parts = line.split("<->").map(_.trim)
  if parts.length != 2 then Left(AocError.ParseError(filename, s"expected '<->' separator: $line"))
  else
    for
      id <- parseInt(filename, parts(0), "program id")
      connections = parts(1).split(",").map(_.trim).withFilter(_.nonEmpty)
        .map(parseInt(filename, _, "connection")).toSeq
      validConnections <- connections
        .foldLeft[Either[AocError, Set[Int]]](Right(Set.empty)) { (acc, conn) =>
          for
            set <- acc
            c <- conn
          yield set + c
        }
    yield Program(id, validConnections)

end parseLine

private def parseInt(filename: String, str: String, context: String): Either[AocError, Int] = scala
  .util.Try(str.toInt).toEither.left
  .map(_ => AocError.ParseError(filename, s"invalid $context: $str"))
