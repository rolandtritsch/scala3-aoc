package aoc2025.day12

import aoc2025.util.AocError

/** Parse the present shapes and the regions that must hold them.
  *
  * The input is split into blocks of consecutive non-blank lines. A block starting with a shape
  * header (`N:`) is one shape's diagram; any other block holds region lines. Shapes are parsed
  * before the regions that refer to them, so a region may only use shape indices already defined.
  */
def parse(filename: String, input: String): Either[AocError, Farm] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1)).toVector
  blocksOf(lines).foldLeft[Either[AocError, Farm]](Right(Farm(Seq.empty, Seq.empty))) {
    (acc, block) => acc.flatMap(farm => parseBlock(filename, block, farm))
  }.flatMap(farm => validateFarm(filename, farm))

/** Split numbered lines into blocks of consecutive non-blank lines. */
private def blocksOf(lines: Vector[(String, Int)]): Vector[Vector[(String, Int)]] = lines
  .dropWhile((line, _) => line.isEmpty) match
  case remaining if remaining.isEmpty => Vector.empty
  case remaining                      =>
    val (block, rest) = remaining.span((line, _) => line.nonEmpty)
    block +: blocksOf(rest)
end blocksOf

/** Parse one block: a shape block when it opens with a shape header, otherwise region lines. */
private def parseBlock(
    filename: String,
    block: Vector[(String, Int)],
    farm: Farm,
): Either[AocError, Farm] = block.headOption match
  case Some((header, lineNumber)) if isShapeHeader(header) =>
    parseShape(filename, header, lineNumber, block.tail)
      .flatMap(shape => addShape(filename, lineNumber, shape, farm))
  case Some(_) => block.foldLeft[Either[AocError, Farm]](Right(farm)) {
      case (acc, (line, lineNumber)) => acc.flatMap { current =>
          parseRegion(filename, lineNumber, line, current.shapes)
            .map(region => current.copy(regions = current.regions :+ region))
        }
    }
  case None => Right(farm)
end parseBlock

/** Whether a line is a shape header such as `0:`. */
private def isShapeHeader(line: String): Boolean = line.endsWith(":") && line.dropRight(1)
  .nonEmpty && line.dropRight(1).forall(_.isDigit)

/** Whether a shape diagram row only holds the shape's `#` marks and `.` gaps. */
private def isShapeRow(row: String): Boolean = row
  .forall(character => character == '#' || character == '.')

/** Parse one shape: its puzzle index from the header, then the cells of its diagram rows. */
private def parseShape(
    filename: String,
    header: String,
    lineNumber: Int,
    rows: Vector[(String, Int)],
): Either[AocError, Shape] =
  if rows.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: shape '$header' has no diagram rows"))
  else
    for
      id <- parseNonNegativeInt(filename, lineNumber, header.dropRight(1))
      cells <- parseShapeCells(filename, lineNumber, rows)
    yield Shape(id, cells)
end parseShape

/** Parse a shape's diagram rows into the cells its `#` marks cover, normalized to (0, 0). */
private def parseShapeCells(
    filename: String,
    lineNumber: Int,
    rows: Vector[(String, Int)],
): Either[AocError, Seq[Cell]] = rows.collectFirst {
  case (row, rowNumber) if !isShapeRow(row) => (rowNumber, s"invalid shape character in '$row'")
} match
  case Some((rowNumber, message)) =>
    Left(AocError.ParseError(filename, s"line $rowNumber: $message"))
  case None =>
    if rows.distinctBy((row, _) => row.length).length > 1 then
      Left(AocError.ParseError(filename, s"line $lineNumber: shape diagram rows differ in width"))
    else
      val cells = rows.zipWithIndex.flatMap { case ((row, _), y) =>
        row.zipWithIndex.collect { case ('#', x) => Cell(x, y) }
      }
      if cells.isEmpty then
        Left(AocError.ParseError(filename, s"line $lineNumber: shape covers no cells"))
      else Right(normalized(cells))
end parseShapeCells

/** Add a parsed shape, rejecting an index that is already defined. */
private def addShape(
    filename: String,
    lineNumber: Int,
    shape: Shape,
    farm: Farm,
): Either[AocError, Farm] =
  if farm.shapes.exists(_.id == shape.id) then
    Left(AocError.ParseError(filename, s"line $lineNumber: duplicate shape index ${shape.id}"))
  else Right(farm.copy(shapes = farm.shapes :+ shape))
end addShape

/** Parse one `WxH: counts` region line into its grid size and present demands. */
private def parseRegion(
    filename: String,
    lineNumber: Int,
    line: String,
    shapes: Seq[Shape],
): Either[AocError, Region] = line.indexOf(':') match
  case -1 =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'WxH: counts', got '$line'"))
  case colonIndex =>
    val sizeText = line.take(colonIndex).trim
    val countsText = line.drop(colonIndex + 1).trim
    sizeText.split("x", -1).toSeq match
      case Seq(widthText, heightText) =>
        for
          width <- parsePositiveInt(filename, lineNumber, widthText, "width")
          height <- parsePositiveInt(filename, lineNumber, heightText, "height")
          counts <- parseCounts(filename, lineNumber, countsText)
          demands <- parseDemands(filename, lineNumber, counts, shapes)
        yield Region(width, height, demands)
      case _ => Left(
          AocError
            .ParseError(filename, s"line $lineNumber: expected WxH region size, got '$sizeText'")
        )
end parseRegion

/** Parse the whitespace-separated present counts of one region line. */
private def parseCounts(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Seq[Int]] =
  if text.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected present counts"))
  else
    text.split("\\s+").toSeq.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { (acc, token) =>
      acc.flatMap(counts => parseNonNegativeInt(filename, lineNumber, token).map(counts :+ _))
    }
end parseCounts

/** Resolve a region's counts against the shape list, keeping the shapes it requests. */
private def parseDemands(
    filename: String,
    lineNumber: Int,
    counts: Seq[Int],
    shapes: Seq[Shape],
): Either[AocError, Seq[Demand]] =
  if counts.length != shapes.length then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected ${shapes.length} present count(s), got ${counts.length}",
    ))
  else
    counts.zipWithIndex.filter((count, _) => count > 0)
      .foldLeft[Either[AocError, Seq[Demand]]](Right(Seq.empty)) {
        case (acc, (count, shapeIndex)) => acc.flatMap(demands =>
            demandFor(filename, lineNumber, count, shapeIndex, shapes).map(demands :+ _)
          )
      }
end parseDemands

/** Build the demand for one shape index, rejecting an index the shape list does not define. */
private def demandFor(
    filename: String,
    lineNumber: Int,
    count: Int,
    shapeIndex: Int,
    shapes: Seq[Shape],
): Either[AocError, Demand] = shapes.find(_.id == shapeIndex) match
  case Some(shape) => Right(Demand(shape, count))
  case None        =>
    Left(AocError.ParseError(filename, s"line $lineNumber: no shape with index $shapeIndex"))
end demandFor

/** Parse a positive decimal region dimension. */
private def parsePositiveInt(
    filename: String,
    lineNumber: Int,
    token: String,
    label: String,
): Either[AocError, Int] = parseNonNegativeInt(filename, lineNumber, token).flatMap { value =>
  if value > 0 then Right(value)
  else
    Left(AocError.ParseError(filename, s"line $lineNumber: $label must be positive, got '$token'"))
}
end parsePositiveInt

/** Parse one non-negative decimal integer. */
private def parseNonNegativeInt(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] =
  if token.isEmpty || !token.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
  else
    token.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: number '$token' out of range"))
end parseNonNegativeInt

/** Require a farm to hold at least one shape and at least one region. */
private def validateFarm(filename: String, farm: Farm): Either[AocError, Farm] =
  if farm.shapes.isEmpty then Left(AocError.ParseError(filename, "expected at least one shape"))
  else if farm.regions.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one region"))
  else Right(farm)
