package aoc2026.day12

import aoc2026.util.AocError

/** Parse the workshop schematic, grouping non-empty lines into room blocks. */
def parse(filename: String, input: String): Either[AocError, Schematic] =
  val numberedLines = input.linesIterator.zipWithIndex.map((line, index) => (line, index + 1)).toSeq
  parseBlocks(filename, groupBlocks(numberedLines))

/** Split lines into runs of consecutive non-empty lines, keeping each line's source number. */
private def groupBlocks(lines: Seq[(String, Int)]): Seq[Seq[(String, Int)]] =
  val (completed, current) = lines
    .foldLeft((Vector.empty[Vector[(String, Int)]], Vector.empty[(String, Int)])) {
      case ((blocks, block), (line, number)) =>
        if line.trim.isEmpty then
          if block.isEmpty then (blocks, block) else (blocks :+ block, Vector.empty)
        else (blocks, block :+ (line, number))
    }
  if current.isEmpty then completed else completed :+ current
end groupBlocks

/** Parse every room block and validate the schematic as a whole. */
private def parseBlocks(
    filename: String,
    blocks: Seq[Seq[(String, Int)]],
): Either[AocError, Schematic] =
  if blocks.isEmpty then Left(AocError.ParseError(filename, "expected at least one room"))
  else
    blocks.grouped(3).toSeq.zipWithIndex
      .foldLeft[Either[AocError, Vector[Room]]](Right(Vector.empty)) { case (acc, (group, index)) =>
        acc.flatMap { rooms =>
          group match
            case Seq(header, recursiveBlock, mundaneBlock) =>
              parseRoomBlock(filename, header, recursiveBlock, mundaneBlock).map(rooms :+ _)
            case _ => Left(AocError.ParseError(
                filename,
                s"room block ${index + 1}: expected header, recursive diagram, and mundane diagram",
              ))
        }
      }.flatMap(rooms => validateSchematic(filename, rooms))
end parseBlocks

/** Parse one room: its header, recursive diagram, and mundane diagram. */
private def parseRoomBlock(
    filename: String,
    header: Seq[(String, Int)],
    recursiveBlock: Seq[(String, Int)],
    mundaneBlock: Seq[(String, Int)],
): Either[AocError, Room] =
  for
    name <- parseHeader(filename, header)
    recursive <- parseRecursiveGrid(filename, name, recursiveBlock)
    mundane <- parseMundaneGrid(filename, name, mundaneBlock)
    _ <-
      if recursive.size == mundane.size then Right(())
      else
        Left(AocError.ParseError(
          filename,
          s"room '$name': recursive diagram is ${recursive.size}x${recursive
              .size} but mundane diagram is ${mundane.size}x${mundane.size}",
        ))
    _ <- validateDoorOpenings(filename, name, mundane)
  yield Room(name, recursive, mundane)
end parseRoomBlock

/** Parse a single `Room "X":` header line. */
private def parseHeader(filename: String, block: Seq[(String, Int)]): Either[AocError, Char] =
  block match
    case Seq((line, number)) =>
      val trimmed = line.trim
      if trimmed.length == 9 && trimmed.startsWith("Room \"") && trimmed.endsWith("\":") then
        Right(trimmed.charAt(6))
      else
        Left(
          AocError
            .ParseError(filename, s"line $number: expected Room \"X\": header, got '$trimmed'")
        )
    case _ =>
      val number = block.headOption.map(_._2).getOrElse(1)
      Left(
        AocError.ParseError(filename, s"line $number: expected a single Room \"X\": header line")
      )
end parseHeader

/** Parse and dimension-check a room's recursive diagram. */
private def parseRecursiveGrid(
    filename: String,
    roomName: Char,
    block: Seq[(String, Int)],
): Either[AocError, Seq[Seq[Char]]] =
  val lines = block.map((text, number) => (text.trim, number))
  lines.headOption match
    case None =>
      Left(AocError.ParseError(filename, s"room '$roomName': recursive diagram is empty"))
    case Some((firstLine, firstNumber)) =>
      val width = firstLine.length
      if width == 0 || width % 2 == 0 then
        Left(AocError.ParseError(
          filename,
          s"line $firstNumber: diagram size must be positive and odd, got $width",
        ))
      else if lines.size != width then
        Left(AocError.ParseError(
          filename,
          s"line $firstNumber: recursive diagram must be ${width}x$width, found ${lines.size} rows",
        ))
      else checkRows(filename, lines, width, "recursive diagram").map(_.map((row, _) => row.toSeq))
end parseRecursiveGrid

/** Parse and dimension-check a room's mundane diagram into passable-cell flags. */
private def parseMundaneGrid(
    filename: String,
    roomName: Char,
    block: Seq[(String, Int)],
): Either[AocError, Seq[Seq[Boolean]]] =
  val lines = block.map((text, number) => (text.trim, number))
  lines.headOption match
    case None => Left(AocError.ParseError(filename, s"room '$roomName': mundane diagram is empty"))
    case Some((firstLine, firstNumber)) =>
      val width = firstLine.length
      if width == 0 || width % 2 == 0 then
        Left(AocError.ParseError(
          filename,
          s"line $firstNumber: diagram size must be positive and odd, got $width",
        ))
      else if lines.size != width then
        Left(AocError.ParseError(
          filename,
          s"line $firstNumber: mundane diagram must be ${width}x$width, found ${lines.size} rows",
        ))
      else
        checkRows(filename, lines, width, "mundane diagram").flatMap { checked =>
          checked.foldLeft[Either[AocError, Vector[Seq[Boolean]]]](Right(Vector.empty)) {
            case (acc, (row, number)) => acc.flatMap { rows =>
                parseMundaneRow(filename, row, number, width).map(converted => rows :+ converted)
              }
          }
        }
end parseMundaneGrid

/** Reject rows whose length differs from the expected square width. */
private def checkRows(
    filename: String,
    lines: Seq[(String, Int)],
    width: Int,
    description: String,
): Either[AocError, Seq[(String, Int)]] = lines.find((line, _) => line.length != width) match
  case Some((line, number)) => Left(AocError.ParseError(
      filename,
      s"line $number: $description row length ${line.length}, expected $width",
    ))
  case None => lines.find((line, _) => line.exists(_.isWhitespace)) match
      case Some((_, number)) =>
        Left(AocError.ParseError(filename, s"line $number: $description contains whitespace"))
      case None => Right(lines)
end checkRows

/** Translate one mundane diagram row: `'.'` is passable, `'#'` is a wall. */
private def parseMundaneRow(
    filename: String,
    row: String,
    lineNumber: Int,
    width: Int,
): Either[AocError, Seq[Boolean]] = row.zipWithIndex
  .foldLeft[Either[AocError, Vector[Boolean]]](Right(Vector.empty)) {
    case (acc, (symbol, column)) => acc.flatMap { cells =>
        symbol match
          case '.' => Right(cells :+ true)
          case '#' => Right(cells :+ false)
          case _   => Left(AocError.ParseError(
              filename,
              s"line $lineNumber column ${column + 1}: expected '#' or '.', got '$symbol'",
            ))
      }
  }.flatMap { cells =>
    if cells.size == width then Right(cells)
    else Left(AocError.ParseError(filename, s"line $lineNumber: wrong row width"))
  }
end parseMundaneRow

/** Confirm each of a room's four outer walls has its middle doorway open. */
private def validateDoorOpenings(
    filename: String,
    roomName: Char,
    mundane: Seq[Seq[Boolean]],
): Either[AocError, Unit] =
  val size = mundane.size
  val missing = Side.values.toSeq.filter { side =>
    val (row, column) = doorCell(side, size)
    !mundane.lift(row).flatMap(_.lift(column)).contains(true)
  }
  missing.headOption match
    case None       => Right(())
    case Some(side) => Left(
        AocError
          .ParseError(filename, s"room '$roomName': mundane diagram is missing its $side doorway")
      )
end validateDoorOpenings

/** Check room names, referenced room names, and the required root room T. */
private def validateSchematic(filename: String, rooms: Vector[Room]): Either[AocError, Schematic] =
  for
    _ <- rooms.groupBy(_.name).collectFirst { case (name, group) if group.size > 1 => name } match
      case Some(name) => Left(AocError.ParseError(filename, s"duplicate room '$name'"))
      case None       => Right(())
    sizes = rooms.map(_.recursive.size).distinct
    size <- sizes match
      case Seq(size) => Right(size)
      case _         => Left(AocError.ParseError(
          filename,
          s"all rooms must share one diagram size, found ${sizes.mkString(", ")}",
        ))
    roomMap = rooms.map(room => room.name -> room).toMap
    _ <- roomMap.values.toSeq.sortBy(_.name)
      .foldLeft[Either[AocError, Unit]](Right(())) { case (acc, room) =>
        acc.flatMap(_ => validateReferences(filename, room, roomMap))
      }
    _ <-
      if roomMap.contains('T') then Right(())
      else Left(AocError.ParseError(filename, "schematic is missing the root room 'T'"))
  yield Schematic(roomMap, size)
end validateSchematic

/** Check that every character in a room's recursive diagram names a known room. */
private def validateReferences(
    filename: String,
    room: Room,
    roomMap: Map[Char, Room],
): Either[AocError, Unit] =
  val unknown = room.recursive.zipWithIndex.flatMap { (row, rowIndex) =>
    row.zipWithIndex.collect {
      case (name, columnIndex) if !roomMap.contains(name) => (name, rowIndex + 1, columnIndex + 1)
    }
  }.headOption
  unknown match
    case None                      => Right(())
    case Some((name, row, column)) => Left(AocError.ParseError(
        filename,
        s"room '${room
            .name}' recursive diagram row $row column $column references unknown room '$name'",
      ))
end validateReferences
