package aoc2021.day07

import aoc2021.util.AocError

/** The validated Day07 input: the swarm of crab submarines. */
final case class Input(swarm: Swarm)
end Input

/** Parse the comma-separated list of crab submarine positions. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val content = input.trim
  if content.isEmpty then Left(AocError.ParseError(filename, "expected at least one crab position"))
  else
    content.split(",", -1).toSeq.zipWithIndex
      .foldLeft[Either[AocError, Seq[Position]]](Right(Seq.empty)) {
        case (result, (token, index)) =>
          for
            positions <- result
            pos <- parsePosition(token).toRight(AocError.ParseError(
              filename,
              s"position ${index + 1}: expected a non-negative integer, found '$token'",
            ))
          yield positions :+ pos
      }.map(positions => Input(Swarm(positions)))
end parse
