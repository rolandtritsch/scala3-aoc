package aoc2019.day08

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** The image dimensions for Day08. */
val ImageWidth: Int = 25
val ImageHeight: Int = 6
val LayerSize: Int = ImageWidth * ImageHeight

/** The decoded image: a sequence of layers, each a sequence of digit characters. */
final case class Image(layers: Seq[Seq[Char]])

/** Load and validate Day08 input. */
def readFile(filename: String): ZIO[Any, AocError, Image] = readResource(filename)(parse)

/** Parse the single-line digit string into layers of (width × height) pixels. */
def parse(filename: String, input: String): Either[AocError, Image] =
  val combined = input.trim.linesIterator.map(_.trim).mkString
  if combined.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else if combined.length % LayerSize != 0 then
    Left(AocError.ParseError(
      filename,
      s"input length ${combined.length} is not a multiple of layer size $LayerSize",
    ))
  else Right(Image(combined.grouped(LayerSize).map(_.toSeq).toSeq))
end parse
