package aoc2017.day15

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day15 input (the two generators' starting values). */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

/** The starting value for each generator. */
final case class Input(generatorA: Long, generatorB: Long)

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.size != 2 then
    Left(AocError.ParseError(filename, "expected exactly two generator starting-value lines"))
  else
    for
      a <- parseStartingValue(filename, lines(0), "A")
      b <- parseStartingValue(filename, lines(1), "B")
    yield Input(a, b)

end parse

private def parseStartingValue(
    filename: String,
    line: String,
    label: String,
): Either[AocError, Long] =
  val prefix = s"Generator $label starts with "
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(filename, s"expected line starting with '$prefix', got '$line'"))
  else
    line.drop(prefix.length).toLongOption
      .toRight(AocError.ParseError(filename, s"expected integer starting value in '$line'"))

end parseStartingValue
