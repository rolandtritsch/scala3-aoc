package aoc2021.day23

import aoc2021.util.AocError

/** A validated Day23 input: four side rooms, each listing its occupants top to bottom. */
final case class Input(rooms: Seq[Room])
end Input

/** Parse the hallway and room diagram, validating its walls, cells, and species counts. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = trimTrailingBlankLines(input.linesIterator.map(_.stripTrailing).toSeq)
  lines match
    case wall +: hallway +: rest if rest.length >= 2 =>
      val roomRowLines = rest.dropRight(1)
      for
        _ <- validateTopWall(filename, wall)
        _ <- validateHallway(filename, hallway)
        floorLine <- rest.lastOption.toRight(AocError.ParseError(filename, "missing floor"))
        _ <- validateFloor(filename, floorLine)
        roomRows <- parseRoomRows(filename, roomRowLines)
        _ <- validateSpeciesCounts(filename, roomRows)
      yield Input(transposeRooms(roomRows))
    case _ =>
      Left(AocError.ParseError(filename, "expected a top wall, hallway, room rows, and a floor"))
end parse

private def trimTrailingBlankLines(lines: Seq[String]): Seq[String] = lines.reverse
  .dropWhile(_.isEmpty).reverse

private def validateTopWall(filename: String, line: String): Either[AocError, Unit] =
  if line == "#############" then Right(())
  else Left(AocError.ParseError(filename, s"expected top wall '#############', found '$line'"))

private def validateHallway(filename: String, line: String): Either[AocError, Unit] =
  if line == "#...........#" then Right(())
  else Left(AocError.ParseError(filename, s"expected empty hallway '#...........#', found '$line'"))

private def validateFloor(filename: String, line: String): Either[AocError, Unit] =
  if line.trim == "#########" then Right(())
  else Left(AocError.ParseError(filename, s"expected floor '#########', found '$line'"))

private def parseRoomRows(
    filename: String,
    rows: Seq[String],
): Either[AocError, Seq[Seq[Option[Species]]]] = rows.zipWithIndex
  .foldLeft[Either[AocError, Seq[Seq[Option[Species]]]]](Right(Vector.empty)) {
    case (result, (line, rowIndex)) =>
      for
        parsed <- result
        row <- parseRoomRow(filename, line, rowIndex)
      yield parsed :+ row
  }
end parseRoomRows

private def parseRoomRow(
    filename: String,
    line: String,
    rowIndex: Int,
): Either[AocError, Seq[Option[Species]]] =
  val normalized = line.stripLeading
  val (expectedLength, cellPositions, wallPositions) =
    if rowIndex == 0 then (13, Seq(3, 5, 7, 9), Seq(0, 1, 2, 4, 6, 8, 10, 11, 12))
    else (9, Seq(1, 3, 5, 7), Seq(0, 2, 4, 6, 8))
  val wallsValid = normalized.length == expectedLength &&
    wallPositions.forall(position => normalized.charAt(position) == '#')
  if !wallsValid then
    Left(AocError.ParseError(filename, s"room row ${rowIndex + 1}: malformed wall line '$line'"))
  else
    cellPositions.foldLeft[Either[AocError, Seq[Option[Species]]]](Right(Vector.empty)) {
      case (result, position) =>
        for
          cells <- result
          cell <- parseCell(filename, normalized.charAt(position), rowIndex, position)
        yield cells :+ cell
    }
end parseRoomRow

private def parseCell(
    filename: String,
    symbol: Char,
    rowIndex: Int,
    position: Int,
): Either[AocError, Option[Species]] = symbol match
  case '.'   => Right(None)
  case 'A'   => Right(Some(Species.Amber))
  case 'B'   => Right(Some(Species.Bronze))
  case 'C'   => Right(Some(Species.Copper))
  case 'D'   => Right(Some(Species.Desert))
  case other => Left(AocError.ParseError(
      filename,
      s"room row ${rowIndex + 1} column ${position + 1}: unexpected cell '$other'",
    ))
end parseCell

private def validateSpeciesCounts(
    filename: String,
    rows: Seq[Seq[Option[Species]]],
): Either[AocError, Unit] =
  val depth = rows.length
  val occupants = rows.flatten.flatten
  Species.values.find(species => occupants.count(_ == species) != depth) match
    case Some(species) =>
      val found = occupants.count(_ == species)
      Left(AocError.ParseError(filename, s"expected $depth ${species} amphipods, found $found"))
    case None => Right(())
end validateSpeciesCounts

private def transposeRooms(rows: Seq[Seq[Option[Species]]]): Seq[Room] = (0 until roomCount).map {
  room =>
    val occupants = rows.map(_.apply(room))
    Room(occupants)
}
