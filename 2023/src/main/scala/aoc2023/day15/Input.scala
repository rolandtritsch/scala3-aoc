package aoc2023.day15

import aoc2023.util.AocError

/** Parse the comma-separated initialization sequence, ignoring newline characters. */
def parse(filename: String, input: String): Either[AocError, Seq[Step]] =
  val sequence = input.filterNot(char => char == '\n' || char == '\r')
  if sequence.isEmpty then Left(AocError.ParseError(filename, "initialization sequence is empty"))
  else
    // split(",", -1) keeps a trailing empty step so `rn=1,` is reported rather than dropped.
    sequence.split(",", -1).toSeq.zipWithIndex
      .foldLeft[Either[AocError, Seq[Step]]](Right(Seq.empty)) { case (acc, (raw, index)) =>
        for
          steps <- acc
          step <- parseStep(filename, raw, index + 1)
        yield steps :+ step
      }
end parse

/** Parse one step, which is either `label-` or `label=<focal length>`. */
private def parseStep(filename: String, raw: String, stepNumber: Int): Either[AocError, Step] =
  if raw.endsWith("-") then
    parseLabel(filename, raw.dropRight(1), stepNumber).map(label => Step(label, Operation.Remove))
  else
    val separator = raw.indexOf('=')
    if separator < 0 then
      Left(AocError.ParseError(filename, s"step $stepNumber: expected '-' or '=': $raw"))
    else
      for
        label <- parseLabel(filename, raw.substring(0, separator), stepNumber)
        focalLength <- parseFocalLength(filename, raw.substring(separator + 1), stepNumber)
      yield Step(label, Operation.Set(focalLength))
end parseStep
