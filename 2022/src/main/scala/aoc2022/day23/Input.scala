package aoc2022.day23

import aoc2022.util.AocError

/** Characters allowed in the grove scan: occupied ground and empty ground. */
private val groveCharacters: Set[Char] = Set('#', '.')

/** Parse the grove scan into the occupied tiles, one per Elf. */
def parse(filename: String, input: String): Either[AocError, Seq[Position]] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    _ <- validateCharacters(filename, grid)
    elves = collectElves(grid)
    _ <- Either.cond(elves.nonEmpty, (), AocError.ParseError(filename, "expected at least one elf"))
  yield elves
end parse

/** Reject empty, ragged, or zero-width grove scans. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a grove scan"))
    case Some(first) =>
      if first.isEmpty then Left(AocError.ParseError(filename, "grove rows must not be empty"))
      else if lines.exists(_.length != first.length) then
        Left(AocError.ParseError(filename, "every grove row must have the same length"))
      else Right(lines)
end validateShape

/** Report the first character that cannot appear in a grove scan. */
private def validateCharacters(filename: String, grid: Seq[String]): Either[AocError, Unit] = grid
  .zipWithIndex.flatMap { case (line, rowIndex) =>
    line.zipWithIndex.collect {
      case (char, columnIndex) if !groveCharacters.contains(char) =>
        AocError.ParseError(
          filename,
          s"row ${rowIndex + 1}, column ${columnIndex + 1}: invalid character '$char'",
        )
    }
  }.headOption.toLeft(())
end validateCharacters

/** Every occupied tile in the scan, in row-major order. */
private def collectElves(grid: Seq[String]): Seq[Position] = grid.zipWithIndex
  .flatMap { case (line, rowIndex) =>
    line.zipWithIndex.collect { case ('#', columnIndex) => Position(rowIndex, columnIndex) }
  }
