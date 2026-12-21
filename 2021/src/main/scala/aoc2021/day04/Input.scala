package aoc2021.day04

import aoc2021.util.AocError

/** The validated bingo draw order and boards for one day's input. */
final case class Input(draws: Seq[Int], boards: Seq[Board])
end Input

private val boardSize = 5

/** Parse a comma-separated draw line followed by blank-separated 5x5 boards. */
def parse(filename: String, input: String): Either[AocError, Input] =
  input.linesIterator.toSeq match
    case drawLine +: rest =>
      for
        draws <- parseDraws(filename, drawLine)
        boards <- parseBoards(filename, groupBoards(rest))
      yield Input(draws, boards)
    case Nil => Left(AocError.ParseError(filename, "expected a bingo draw line"))
end parse

/** Split the lines after the draw line into blank-separated groups, keeping 1-based file line
  * numbers.
  */
private def groupBoards(lines: Seq[String]): Seq[Seq[(String, Int)]] =
  val numbered = lines.zipWithIndex.map((line, index) => (line, index + 2))
  val (groups, current) = numbered
    .foldLeft((Vector.empty[Vector[(String, Int)]], Vector.empty[(String, Int)])) {
      case ((done, building), entry @ (line, _)) =>
        if line.trim.isEmpty then
          (if building.isEmpty then done else done :+ building, Vector.empty)
        else (done, building :+ entry)
    }
  if current.isEmpty then groups else groups :+ current
end groupBoards

private def parseDraws(filename: String, line: String): Either[AocError, Seq[Int]] =
  if line.trim.isEmpty then
    Left(AocError.ParseError(filename, "line 1: expected comma-separated draw numbers"))
  else
    line.split(",", -1).map(_.trim).toSeq.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) {
      (result, token) =>
        for
          draws <- result
          number <- parseNumber(filename, token, 1)
        yield draws :+ number
    }
end parseDraws

private def parseBoards(
    filename: String,
    groups: Seq[Seq[(String, Int)]],
): Either[AocError, Seq[Board]] =
  if groups.isEmpty then Left(AocError.ParseError(filename, "expected at least one board"))
  else
    groups.foldLeft[Either[AocError, Seq[Board]]](Right(Seq.empty)) { (result, group) =>
      for
        boards <- result
        board <- parseBoard(filename, group)
      yield boards :+ board
    }
end parseBoards

private def parseBoard(filename: String, lines: Seq[(String, Int)]): Either[AocError, Board] =
  if lines.length != boardSize then
    val lineNumber = lines.headOption.map(_._2).getOrElse(1)
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a board with $boardSize rows, found ${lines.length}",
    ))
  else
    lines.foldLeft[Either[AocError, Vector[Vector[Int]]]](Right(Vector.empty)) {
      case (result, (line, lineNumber)) =>
        for
          rows <- result
          row <- parseRow(filename, line, lineNumber)
        yield rows :+ row
    }.map(Board.apply)
end parseBoard

private def parseRow(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Vector[Int]] =
  val tokens = line.trim.split("\\s+", -1).toSeq
  if tokens.length != boardSize then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected $boardSize numbers, found ${tokens.length}",
    ))
  else
    tokens.foldLeft[Either[AocError, Vector[Int]]](Right(Vector.empty)) { (result, token) =>
      for
        row <- result
        number <- parseNumber(filename, token, lineNumber)
      yield row :+ number
    }
end parseRow

private def parseNumber(filename: String, text: String, lineNumber: Int): Either[AocError, Int] =
  text.toIntOption.filter(_ >= 0)
    .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid number '$text'"))
