package aoc2021.day02

import aoc2021.util.AocError

/** The validated sequence of planned submarine commands. */
final case class Input(course: Seq[Command])
end Input

/** Parse one `direction distance` command per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one course command"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Command]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          commands <- result
          command <- parseCommand(line).toRight(
            AocError
              .ParseError(filename, s"line ${index + 1}: expected a course command, found '$line'")
          )
        yield commands :+ command
    }.map(Input(_))
end parse
