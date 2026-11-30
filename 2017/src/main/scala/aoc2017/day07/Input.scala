package aoc2017.day07

import aoc2017.util.AocError

final case class Input(programs: Vector[Program])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one line"))
  else
    lines.foldLeft[Either[AocError, Vector[Program]]](Right(Vector.empty)) { (acc, line) =>
      for
        programs <- acc
        program <- parseLine(filename, line)
      yield programs :+ program
    }.map(Input.apply)
end parse

private def parseLine(filename: String, line: String): Either[AocError, Program] =
  val parts = line.split(" -> ")
  val header = parts(0).trim
  val children = if parts.length > 1 then parts(1).split(",").map(_.trim).toVector else Vector.empty

  val headerPattern = """(\w+) \((\d+)\)""".r
  header match
    case headerPattern(name, weightStr) => weightStr.toIntOption
        .toRight(AocError.ParseError(filename, s"invalid weight: $weightStr"))
        .map(weight => Program(name, weight, children))
    case _ => Left(AocError.ParseError(filename, s"invalid line format: $line"))
end parseLine
