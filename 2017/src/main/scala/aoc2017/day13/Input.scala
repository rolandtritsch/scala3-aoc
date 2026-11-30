package aoc2017.day13

import aoc2017.util.AocError

final case class Input(layers: Map[Int, Layer])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one layer"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Map[Int, Layer]]](Right(Map.empty)) {
      case (acc, (line, index)) =>
        for
          map <- acc
          layer <- Layer.parse(line, index + 1)
          _ <- checkDuplicateDepth(map, layer.depth)
        yield map + (layer.depth -> layer)
    }.map(Input.apply)
end parse

private def checkDuplicateDepth(map: Map[Int, Layer], depth: Int): Either[AocError, Unit] =
  if map.contains(depth) then Left(AocError.ParseError("Day13", s"duplicate depth: $depth"))
  else Right(())
