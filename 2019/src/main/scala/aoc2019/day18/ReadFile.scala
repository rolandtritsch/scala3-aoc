package aoc2019.day18

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** A position on the map. */
final case class Pos(x: Int, y: Int)

/** Parsed map data. */
final case class MapData(
    grid: Seq[String],
    entrance: Pos,
    keys: Map[Char, Pos],
    doors: Map[Char, Pos],
)

/** Load and validate Day18 input. */
def readFile(filename: String): ZIO[Any, AocError, MapData] = readResource(filename)(parse)

/** Parse the map grid. */
def parse(filename: String, input: String): Either[AocError, MapData] =
  val lines = input.trim.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    val grid = lines
    val width = grid.head.length
    if !grid.forall(_.length == width) then
      Left(AocError.ParseError(filename, "inconsistent line lengths"))
    else
      val entranceOpt = grid.zipWithIndex
        .flatMap((line, y) => line.zipWithIndex.collect { case ('@', x) => Pos(x, y) }).headOption
      val keys = grid.zipWithIndex.flatMap { (line, y) =>
        line.zipWithIndex.collect { case (c, x) if c >= 'a' && c <= 'z' => (c, Pos(x, y)) }
      }.toMap
      val doors = grid.zipWithIndex.flatMap { (line, y) =>
        line.zipWithIndex.collect { case (c, x) if c >= 'A' && c <= 'Z' => (c, Pos(x, y)) }
      }.toMap

      val missingDoorKey = doors.keys.find(d => !keys.contains(d.toLower))
      missingDoorKey match
        case Some(door) => Left(AocError.ParseError(filename, s"door $door has no matching key"))
        case None       => entranceOpt match
            case None           => Left(AocError.ParseError(filename, "no entrance found"))
            case Some(entrance) => Right(MapData(grid, entrance, keys, doors))
end parse
