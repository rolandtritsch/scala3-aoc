package aoc2021.day22

import aoc2021.util.AocError

/** A validated Day22 input: the ordered list of reboot steps. */
final case class Input(steps: Seq[Step])
end Input

private val stepPattern =
  """(on|off) x=(-?\d+)\.\.(-?\d+),y=(-?\d+)\.\.(-?\d+),z=(-?\d+)\.\.(-?\d+)""".r

/** Parse each line as a reboot step, reporting the offending line on any malformed input. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one reboot step"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Step]]](Right(Vector.empty)) {
      case (result, (line, index)) =>
        for
          steps <- result
          step <- parseStep(filename, line, index + 1)
        yield steps :+ step
    }.map(Input.apply)
end parse

private def parseStep(filename: String, line: String, lineNumber: Int): Either[AocError, Step] =
  line match
    case stepPattern(actionText, xLo, xHi, yLo, yHi, zLo, zHi) =>
      for
        action <- parseAction(filename, lineNumber, actionText)
        x <- parseRange(filename, lineNumber, "x", xLo, xHi)
        y <- parseRange(filename, lineNumber, "y", yLo, yHi)
        z <- parseRange(filename, lineNumber, "z", zLo, zHi)
      yield Step(action, Cuboid(x, y, z))
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected a reboot step like 'on x=1..2,y=3..4,z=5..6', found '$line'",
      ))
end parseStep

private def parseAction(filename: String, lineNumber: Int, text: String): Either[AocError, Action] =
  text match
    case "on"  => Right(Action.On)
    case "off" => Right(Action.Off)
    case _     => Left(
        AocError.ParseError(filename, s"line $lineNumber: expected 'on' or 'off', found '$text'")
      )
end parseAction

private def parseRange(
    filename: String,
    lineNumber: Int,
    axis: String,
    loText: String,
    hiText: String,
): Either[AocError, AxisRange] =
  for
    lo <- loText.toIntOption.toRight(AocError.ParseError(
      filename,
      s"line $lineNumber: axis $axis lower bound '$loText' is not an integer",
    ))
    hi <- hiText.toIntOption.toRight(AocError.ParseError(
      filename,
      s"line $lineNumber: axis $axis upper bound '$hiText' is not an integer",
    ))
    range <- Option.when(lo <= hi)(AxisRange(lo, hi)).toRight(AocError.ParseError(
      filename,
      s"line $lineNumber: axis $axis range $lo..$hi has lo greater than hi",
    ))
  yield range
end parseRange
