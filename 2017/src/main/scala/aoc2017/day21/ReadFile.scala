package aoc2017.day21

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day21 input: the book of enhancement rules. */
def readFile(filename: String): ZIO[Any, AocError, RuleBook] = readResource(filename)(parse)

def parse(filename: String, input: String): Either[AocError, RuleBook] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected enhancement rules"))
  else parseRules(filename, lines).map(RuleBook.fromRules)

private def parseRules(filename: String, lines: Vector[String]): Either[AocError, Vector[Rule]] =
  lines.indices.foldLeft[Either[AocError, Vector[Rule]]](Right(Vector.empty)) { (acc, index) =>
    for
      rules <- acc
      rule <- parseRule(filename, lines(index), index + 1)
    yield rules :+ rule
  }
end parseRules

private def parseRule(filename: String, line: String, position: Int): Either[AocError, Rule] = line
  .split(" => ") match
  case Array(inputPattern, outputPattern) =>
    for
      input <- Grid.fromPattern(inputPattern).toRight(
        AocError.ParseError(filename, s"invalid input pattern '$inputPattern' at line $position")
      )
      output <- Grid.fromPattern(outputPattern).toRight(
        AocError.ParseError(filename, s"invalid output pattern '$outputPattern' at line $position")
      )
      _ <- validateSizes(filename, input, output, position)
    yield Rule(input, output)
  case _ => Left(AocError.ParseError(filename, s"malformed rule '$line' at line $position"))
end parseRule

private def validateSizes(
    filename: String,
    input: Grid,
    output: Grid,
    position: Int,
): Either[AocError, Unit] =
  val expected = input.size + 1
  if output.size == expected then Right(())
  else
    Left(AocError.ParseError(
      filename,
      s"output size ${output.size} does not follow input size ${input.size} at line $position",
    ))
end validateSizes
