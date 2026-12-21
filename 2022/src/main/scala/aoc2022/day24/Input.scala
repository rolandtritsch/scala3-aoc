package aoc2022.day24

import aoc2022.util.AocError

private val mapCharacters: Set[Char] = Set('#', '.', '^', 'v', '<', '>')

/** Parse the valley map: a walled rectangle with one opening in the top row and one in the bottom.
  */
def parse(filename: String, input: String): Either[AocError, Valley] =
  val lines = input.linesIterator.toSeq
  for
    grid <- validateShape(filename, lines)
    _ <- validateCharacters(filename, grid)
    _ <- validateInterior(filename, grid)
    _ <- validateSideWalls(filename, grid)
    entrance <- findOpening(filename, "top row", grid, 0)
    exit <- findOpening(filename, "bottom row", grid, grid.size - 1)
    blizzards <- parseBlizzards(filename, grid)
  yield Valley(grid.size, grid.headOption.fold(0)(_.length), blizzards, entrance, exit)
end parse

/** Reject empty, ragged, or too small maps. */
private def validateShape(filename: String, lines: Seq[String]): Either[AocError, Seq[String]] =
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected a valley map"))
    case Some(first) =>
      val width = first.length
      if lines.exists(_.length != width) then
        Left(AocError.ParseError(filename, "every valley row must have the same length"))
      else if lines.size < 3 || width < 3 then
        Left(AocError.ParseError(filename, "valley needs at least one interior row and column"))
      else Right(lines)
end validateShape

/** Report the first character that cannot appear in a valley map. */
private def validateCharacters(filename: String, grid: Seq[String]): Either[AocError, Unit] = grid
  .zipWithIndex.flatMap { case (line, rowIndex) =>
    line.zipWithIndex.collect {
      case (char, columnIndex) if !mapCharacters.contains(char) =>
        AocError.ParseError(
          filename,
          s"row ${rowIndex + 1}, column ${columnIndex + 1}: invalid character '$char'",
        )
    }
  }.headOption.toLeft(())
end validateCharacters

/** Reject walls inside the border; the interior holds only ground and blizzards. */
private def validateInterior(filename: String, grid: Seq[String]): Either[AocError, Unit] =
  val height = grid.size
  grid.zipWithIndex.flatMap { case (line, rowIndex) =>
    line.zipWithIndex.collect {
      case ('#', columnIndex)
        if rowIndex > 0 && rowIndex < height - 1 && columnIndex > 0 &&
          columnIndex < line.length - 1 =>
        AocError.ParseError(
          filename,
          s"row ${rowIndex + 1}, column ${columnIndex + 1}: wall inside the valley",
        )
    }
  }.headOption.toLeft(())
end validateInterior

/** Reject openings in the left or right wall column. */
private def validateSideWalls(filename: String, grid: Seq[String]): Either[AocError, Unit] =
  val height = grid.size
  grid.zipWithIndex.collectFirst {
    case (line, rowIndex)
      if rowIndex > 0 && rowIndex < height - 1 &&
        (line.headOption != Some('#') || line.lastOption != Some('#')) =>
      AocError.ParseError(filename, s"row ${rowIndex + 1}: side walls must be solid")
  }.toLeft(())
end validateSideWalls

/** The single open (non-wall) cell of the named border row. */
private def findOpening(
    filename: String,
    label: String,
    grid: Seq[String],
    rowIndex: Int,
): Either[AocError, Position] =
  val openings = grid.lift(rowIndex).fold(Seq.empty[(Char, Int)]) { line =>
    line.zipWithIndex.filter { case (char, _) => char != '#' }.toSeq
  }
  openings match
    case Seq(('.', columnIndex)) => Right(Position(rowIndex, columnIndex))
    case Seq()                   => Left(AocError.ParseError(filename, s"$label has no opening"))
    case Seq((_, _)) => Left(AocError.ParseError(filename, s"$label opening is not ground"))
    case _           => Left(AocError.ParseError(filename, s"$label has several openings"))
end findOpening

/** Every arrow in the map as a blizzard starting at that cell. */
private def parseBlizzards(filename: String, grid: Seq[String]): Either[AocError, Seq[Blizzard]] =
  grid.zipWithIndex.flatMap { case (line, rowIndex) =>
    line.zipWithIndex.collect {
      case (char, columnIndex) if char != '#' && char != '.' =>
        for direction <- parseDirection(filename, rowIndex, columnIndex, char)
        yield Blizzard(Position(rowIndex, columnIndex), direction)
    }
  }.foldLeft[Either[AocError, Seq[Blizzard]]](Right(Seq.empty)) { (result, blizzard) =>
    for
      blizzards <- result
      next <- blizzard
    yield blizzards :+ next
  }
end parseBlizzards

/** Map one arrow symbol to its direction. */
private def parseDirection(
    filename: String,
    rowIndex: Int,
    columnIndex: Int,
    char: Char,
): Either[AocError, Direction] = char match
  case '^' => Right(Direction.Up)
  case 'v' => Right(Direction.Down)
  case '<' => Right(Direction.Left)
  case '>' => Right(Direction.Right)
  case _   => Left(AocError.ParseError(
      filename,
      s"row ${rowIndex + 1}, column ${columnIndex + 1}: invalid blizzard '$char'",
    ))
end parseDirection
