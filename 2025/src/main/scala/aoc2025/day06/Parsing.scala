package aoc2025.day06

import aoc2025.util.AocError

/** Parse a column-aligned worksheet, splitting it into problems at columns of only blanks. */
def parse(filename: String, input: String): Either[AocError, Worksheet] =
  for
    lines <- worksheetLines(filename, input)
    width = lines.map(_.length).max
    padded = lines.map(_.padTo(width, ' '))
    digitCells <- parseDigitRows(filename, padded.init)
    operatorCells <- parseOperatorRow(filename, padded.last)
    blocks = columnBlocks(isBlankColumn(digitCells, operatorCells))
    problems <- blocks.zipWithIndex
      .foldLeft[Either[AocError, Seq[Problem]]](Right(Seq.empty)) { case (acc, (block, index)) =>
        acc.flatMap(seen =>
          parseProblem(filename, digitCells, operatorCells, block, index).map(seen :+ _)
        )
      }
  yield Worksheet(problems)
end parse

/** The worksheet's lines, rejecting a blank row between the numbers and the operator row. */
private def worksheetLines(filename: String, input: String): Either[AocError, Seq[String]] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.length < 2 then
    Left(AocError.ParseError(filename, "expected at least one number row above an operator row"))
  else
    lines.zipWithIndex.collectFirst { case (line, index) if line.isBlank => index + 1 } match
      case Some(blankLine) =>
        Left(AocError.ParseError(filename, s"line $blankLine: unexpected blank worksheet row"))
      case None => Right(lines)
end worksheetLines

/** Parse every number row into cells, rejecting characters that are neither digits nor blanks. */
private def parseDigitRows(
    filename: String,
    lines: Seq[String],
): Either[AocError, Seq[Seq[Option[Int]]]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Seq[Seq[Option[Int]]]]](Right(Seq.empty)) { case (acc, (line, row)) =>
    acc.flatMap(cells => parseDigitRow(filename, row + 1, line).map(cells :+ _))
  }
end parseDigitRows

/** Parse one number row into one cell per column. */
private def parseDigitRow(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Seq[Option[Int]]] = line.zipWithIndex
  .foldLeft[Either[AocError, Seq[Option[Int]]]](Right(Seq.empty)) {
    case (acc, (character, column)) => acc.flatMap(cells =>
        digitCell(character).fold(
          invalid =>
            Left(AocError.ParseError(
              filename,
              s"line $lineNumber, column ${column + 1}: invalid worksheet character '$invalid'",
            )),
          cell => Right(cells :+ cell),
        )
      )
  }
end parseDigitRow

/** One number-row cell: the digit written in it, or `None` for a blank. */
private def digitCell(character: Char): Either[Char, Option[Int]] = character match
  case ' '                    => Right(None)
  case digit if digit.isDigit => Right(Some(digit.asDigit))
  case other                  => Left(other)

/** Parse the operator row into one operator per column, `None` outside the operators. */
private def parseOperatorRow(
    filename: String,
    line: String,
): Either[AocError, Seq[Option[Operator]]] = line.zipWithIndex
  .foldLeft[Either[AocError, Seq[Option[Operator]]]](Right(Seq.empty)) {
    case (acc, (character, column)) => acc.flatMap(cells =>
        operatorCell(character).fold(
          invalid =>
            Left(AocError.ParseError(
              filename,
              s"operator line, column ${column + 1}: invalid operator '$invalid'",
            )),
          cell => Right(cells :+ cell),
        )
      )
  }
end parseOperatorRow

/** One operator-row cell: `+` for addition, `*` for multiplication, `None` for a blank. */
private def operatorCell(character: Char): Either[Char, Option[Operator]] = character match
  case ' '   => Right(None)
  case '+'   => Right(Some(Operator.Add))
  case '*'   => Right(Some(Operator.Multiply))
  case other => Left(other)

/** Which columns hold nothing but blanks, and therefore separate adjacent problems. */
private def isBlankColumn(
    digitCells: Seq[Seq[Option[Int]]],
    operatorCells: Seq[Option[Operator]],
): Seq[Boolean] = operatorCells.zipWithIndex.map { (operatorCell, column) =>
  operatorCell.isEmpty && digitCells.forall(row => row(column).isEmpty)
}
end isBlankColumn

/** The maximal runs of non-blank columns, as zero-based half-open ranges. */
private def columnBlocks(blankColumns: Seq[Boolean]): Seq[(Int, Int)] =
  def blocksFrom(column: Int, acc: Seq[(Int, Int)]): Seq[(Int, Int)] =
    val start = blankColumns.indexOf(false, column)
    if start < 0 then acc.reverse
    else
      val end = blankColumns.indexOf(true, start) match
        case -1      => blankColumns.length
        case blankAt => blankAt
      blocksFrom(end, (start, end) +: acc)
  end blocksFrom
  blocksFrom(0, Seq.empty)
end columnBlocks

/** Build one problem from its columns, validating its operator and digit layout. */
private def parseProblem(
    filename: String,
    digitCells: Seq[Seq[Option[Int]]],
    operatorCells: Seq[Option[Operator]],
    block: (Int, Int),
    index: Int,
): Either[AocError, Problem] =
  val (start, end) = block
  val cells = digitCells.map(_.slice(start, end))
  operatorCells.slice(start, end).flatten match
    case Seq(operator) => validateProblem(filename, index, cells).map(_ => Problem(cells, operator))
    case operators     => Left(AocError.ParseError(
        filename,
        s"problem ${index + 1}: expected one operator in columns ${start + 1}-$end, " +
          s"found ${operators.length}",
      ))
end parseProblem

/** Validate that every row and column of a problem holds one non-empty run of digits. */
private def validateProblem(
    filename: String,
    index: Int,
    cells: Seq[Seq[Option[Int]]],
): Either[AocError, Unit] =
  def invalidLine(lines: Seq[Seq[Option[Int]]], label: String): Option[AocError] = lines
    .zipWithIndex
    .collectFirst { case (line, lineIndex) if !isContiguousDigits(line) => lineIndex + 1 }
    .map(lineNumber =>
      AocError.ParseError(
        filename,
        s"problem ${index + 1}: $label $lineNumber does not hold one contiguous run of digits",
      )
    )
  end invalidLine
  invalidLine(cells, "row").orElse(invalidLine(cells.transpose, "column")).toLeft(())
end validateProblem

/** Whether a sequence of cells holds one non-empty contiguous run of digits. */
private def isContiguousDigits(cells: Seq[Option[Int]]): Boolean =
  val digitIndexes = cells.zipWithIndex.collect { case (Some(_), index) => index }
  digitIndexes.nonEmpty && digitIndexes.last - digitIndexes.head + 1 == digitIndexes.length
