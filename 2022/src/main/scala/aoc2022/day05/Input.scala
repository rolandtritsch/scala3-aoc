package aoc2022.day05

import scala.util.matching.Regex

import aoc2022.util.AocError

/** The drawing plus rearrangement procedure.
  *
  * Each stack is ordered bottom-to-top, so the last element is the top crate. Stacks are kept in a
  * `Vector` because stack numbers index them directly in O(1).
  */
final case class Input(stacks: Vector[Seq[Crate]], moves: Seq[Move])
end Input

private val movePattern: Regex = """move (\d+) from (\d+) to (\d+)""".r

/** Parse the stack drawing, the blank separator, and the moves. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  val separatorIndex = lines.indexWhere(_.trim.isEmpty)
  if separatorIndex < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between stacks and moves"))
  else
    for
      stacks <- parseStacks(filename, lines.take(separatorIndex))
      moves <- parseMoves(filename, lines.drop(separatorIndex + 1), stacks.length)
    yield Input(stacks, moves)
end parse

private def parseStacks(
    filename: String,
    drawing: Seq[String],
): Either[AocError, Vector[Seq[Crate]]] = drawing.lastOption match
  case None => Left(AocError.ParseError(filename, "expected a stack drawing and label row"))
  case Some(labelLine) =>
    for
      stackCount <- parseStackCount(filename, labelLine)
      stacks <- fillStacks(filename, drawing.init, stackCount)
    yield stacks
end parseStacks

private def parseStackCount(filename: String, labelLine: String): Either[AocError, Int] =
  val tokens = labelLine.trim.split("\\s+").toSeq
  tokens.map(_.toIntOption) match
    case numbers if numbers.nonEmpty && numbers.forall(_.isDefined) =>
      val indices = numbers.flatten
      if indices == (1 to indices.length) then Right(indices.length)
      else Left(AocError.ParseError(filename, s"stack labels must be 1..n: '$labelLine'"))
    case _ => Left(AocError.ParseError(filename, s"invalid stack label row: '$labelLine'"))
end parseStackCount

private def fillStacks(
    filename: String,
    rows: Seq[String],
    stackCount: Int,
): Either[AocError, Vector[Seq[Crate]]] =
  val empty = Vector.fill(stackCount)(Seq.empty[Crate])
  rows.foldRight[Either[AocError, Vector[Seq[Crate]]]](Right(empty)) { (row, result) =>
    for
      stacks <- result
      crates <- parseRow(filename, row, stackCount)
    yield stacks.zip(crates).map((column, maybeCrate) => maybeCrate.fold(column)(column :+ _))
  }
end fillStacks

private def parseRow(
    filename: String,
    row: String,
    stackCount: Int,
): Either[AocError, Vector[Option[Crate]]] = (0 until stackCount)
  .foldLeft[Either[AocError, Vector[Option[Crate]]]](Right(Vector.empty)) { (result, index) =>
    for
      crates <- result
      maybeCrate <- parseSlot(filename, row, index)
    yield crates :+ maybeCrate
  }
end parseRow

private def parseSlot(filename: String, row: String, index: Int): Either[AocError, Option[Crate]] =
  val position = 1 + index * 4
  if position >= row.length || row(position) == ' ' then Right(None)
  else if position > 0 && row(position - 1) == '[' && position + 1 < row.length &&
    row(position + 1) == ']'
  then
    val value = row(position)
    if value.isUpper then Right(Some(crate(value)))
    else Left(AocError.ParseError(filename, s"crate '$value' is not an uppercase letter"))
  else Left(AocError.ParseError(filename, s"malformed crate at column ${index + 1}: '$row'"))
end parseSlot

private def parseMoves(
    filename: String,
    lines: Seq[String],
    stackCount: Int,
): Either[AocError, Seq[Move]] =
  val moveLines = lines.filter(_.trim.nonEmpty)
  if moveLines.isEmpty then Left(AocError.ParseError(filename, "expected at least one move"))
  else
    moveLines.zipWithIndex.foldLeft[Either[AocError, Seq[Move]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          moves <- result
          move <- parseMove(filename, line.trim, stackCount, index + 1)
        yield moves :+ move
    }
end parseMoves

private def parseMove(
    filename: String,
    line: String,
    stackCount: Int,
    lineNumber: Int,
): Either[AocError, Move] = line match
  case movePattern(countText, fromText, toText) =>
    val parsed =
      for
        count <- countText.toIntOption
        from <- fromText.toIntOption
        to <- toText.toIntOption
      yield (count, from, to)
    parsed match
      case Some((count, from, to))
        if count > 0 && from >= 1 && from <= stackCount && to >= 1 && to <= stackCount =>
        Right(Move(count, from, to))
      case _ => Left(AocError.ParseError(filename, s"line $lineNumber: invalid move: '$line'"))
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: invalid move: '$line'"))
end parseMove
