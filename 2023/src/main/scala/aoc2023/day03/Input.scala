package aoc2023.day03

import scala.annotation.tailrec

import aoc2023.util.AocError

/** Parse the schematic grid, rejecting blank, ragged, or whitespace-bearing input. */
def parse(filename: String, input: String): Either[AocError, Schematic] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one schematic line"))
  else if lines.exists(_.isEmpty) then
    Left(AocError.ParseError(filename, s"line ${lines.indexWhere(_.isEmpty) + 1}: empty line"))
  else
    val width = lines.head.length
    lines.zipWithIndex.find((line, _) => line.length != width) match
      case Some((line, index)) => Left(AocError.ParseError(
          filename,
          s"line ${index + 1}: expected width $width but found ${line.length}",
        ))
      case None => validateCharacters(filename, lines).flatMap(_ => buildSchematic(filename, lines))
end parse

/** Reject characters that have no place in the schematic (only whitespace is malformed). */
private def validateCharacters(filename: String, lines: Seq[String]): Either[AocError, Unit] =
  val invalid = lines.zipWithIndex.collectFirst {
    case (line, row) if line.exists(_.isWhitespace) =>
      val col = line.indexWhere(_.isWhitespace)
      (row, col)
  }
  invalid match
    case Some((row, col)) => Left(
        AocError
          .ParseError(filename, s"line ${row + 1}: unexpected whitespace at column ${col + 1}")
      )
    case None => Right(())
end validateCharacters

/** Build numbers and symbol positions from an already validated rectangular grid. */
private def buildSchematic(filename: String, lines: Seq[String]): Either[AocError, Schematic] =
  val numbersEither = lines.zipWithIndex
    .foldLeft[Either[AocError, Seq[EngineNumber]]](Right(Seq.empty)) { case (acc, (line, row)) =>
      for
        numbers <- acc
        rowNumbers <- parseRow(filename, row, line)
      yield numbers ++ rowNumbers
    }
  numbersEither.map { numbers =>
    val symbols = lines.zipWithIndex.flatMap { (line, row) =>
      line.zipWithIndex.collect {
        case (char, col) if !char.isDigit && char != '.' =>
          SymbolCell(symbolKind(char), Position(row, col))
      }
    }
    Schematic(numbers, symbols)
  }
end buildSchematic

/** Translate one symbol character into the domain value the puzzle distinguishes. */
private def symbolKind(char: Char): SymbolKind =
  if char == '*' then SymbolKind.Gear else SymbolKind.Other

/** Extract every maximal digit run on one row, keeping each digit's positions. */
private def parseRow(
    filename: String,
    row: Int,
    line: String,
): Either[AocError, Seq[EngineNumber]] = parseFrom(filename, row, line, 0, Seq.empty)

@tailrec
private def parseFrom(
    filename: String,
    row: Int,
    line: String,
    from: Int,
    acc: Seq[EngineNumber],
): Either[AocError, Seq[EngineNumber]] =
  val start = (from until line.length).find(col => line.charAt(col).isDigit)
  start match
    case None           => Right(acc)
    case Some(startCol) =>
      val length = line.segmentLength(_.isDigit, startCol)
      val endCol = startCol + length
      val digits = line.substring(startCol, endCol)
      digits.toIntOption match
        case None =>
          Left(AocError.ParseError(filename, s"line ${row + 1}: invalid number '$digits'"))
        case Some(value) =>
          val positions = (startCol until endCol).map(col => Position(row, col))
          parseFrom(filename, row, line, endCol, acc :+ EngineNumber(value, positions))
end parseFrom
