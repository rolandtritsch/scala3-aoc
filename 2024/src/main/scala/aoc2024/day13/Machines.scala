package aoc2024.day13

import aoc2024.util.AocError

/** Validated Day13 input: the claw machines, each described by a three-line block. */
final case class Machines(values: Seq[ClawMachine])

/** How many lines the input spends on one machine: Button A, Button B, then Prize. */
private val LinesPerMachine: Int = 3

/** One "Button A: X+94, Y+34" or "Button B: X+22, Y+67" line. */
private val ButtonLine = """Button ([AB]): X\+(\d+), Y\+(\d+)""".r

/** One "Prize: X=8400, Y=5400" line. */
private val PrizeLine = """Prize: X=(\d+), Y=(\d+)""".r

/** Parse blank-line-separated blocks of Button A, Button B, and Prize lines. */
def parse(filename: String, input: String): Either[AocError, Machines] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (index + 1, line.trim)).toSeq
  splitBlocks(lines).zipWithIndex.foldLeft[Either[AocError, Seq[ClawMachine]]](Right(Seq.empty)) {
    case (acc, (block, index)) => acc
        .flatMap(machines => parseMachine(filename, block, index + 1).map(machines :+ _))
  }.flatMap(machines =>
    if machines.isEmpty then Left(AocError.ParseError(filename, "expected at least one machine"))
    else Right(Machines(machines))
  )
end parse

/** Group lines into blank-line-separated blocks, keeping each line's 1-based line number. */
private def splitBlocks(lines: Seq[(Int, String)]): Seq[Seq[(Int, String)]] =
  val (completed, pending) = lines
    .foldLeft((Seq.empty[Seq[(Int, String)]], Seq.empty[(Int, String)])) {
      case ((blocks, current), entry @ (_, text)) =>
        if text.nonEmpty then (blocks, current :+ entry)
        else if current.isEmpty then (blocks, current)
        else (blocks :+ current, Seq.empty)
    }
  if pending.isEmpty then completed else completed :+ pending
end splitBlocks

/** Parse one machine's block: Button A, then Button B, then its prize position. */
private def parseMachine(
    filename: String,
    block: Seq[(Int, String)],
    machineNumber: Int,
): Either[AocError, ClawMachine] = block match
  case Seq((lineA, textA), (lineB, textB), (linePrize, textPrize)) =>
    for
      buttonA <- parseButton(filename, lineA, textA, "A")
      buttonB <- parseButton(filename, lineB, textB, "B")
      prize <- parsePrize(filename, linePrize, textPrize)
    yield ClawMachine(buttonA, buttonB, prize)
  case _ =>
    val lineNumber = block.lastOption.map((line, _) => line).getOrElse(0)
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: machine $machineNumber: expected $LinesPerMachine lines, found ${block
          .size}",
    ))
end parseMachine

/** Parse a Button line, requiring the label the block expects at this position. */
private def parseButton(
    filename: String,
    lineNumber: Int,
    text: String,
    label: String,
): Either[AocError, Button] = text match
  case ButtonLine(foundLabel, x, y) if foundLabel == label =>
    for
      dx <- parseCoordinate(filename, lineNumber, "X", x)
      dy <- parseCoordinate(filename, lineNumber, "Y", y)
    yield Button(dx, dy)
  case _ => Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected 'Button $label: X+<dx>, Y+<dy>', found '$text'",
    ))
end parseButton

/** Parse a Prize line into the position the claw has to reach. */
private def parsePrize(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Position] = text match
  case PrizeLine(x, y) =>
    for
      px <- parseCoordinate(filename, lineNumber, "X", x)
      py <- parseCoordinate(filename, lineNumber, "Y", y)
    yield Position(px, py)
  case _ => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected 'Prize: X=<x>, Y=<y>', found '$text'")
    )
end parsePrize

/** Parse a non-negative coordinate, rejecting values that do not fit in a `Long`. */
private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    axis: String,
    digits: String,
): Either[AocError, Long] = digits.toLongOption.filter(_ >= 0).toRight(
  AocError.ParseError(filename, s"line $lineNumber: $axis coordinate out of range: $digits")
)
end parseCoordinate
