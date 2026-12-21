package aoc2021.day20

import aoc2021.util.AocError

/** A bounded image; every pixel outside its bounds equals `background`.
  *
  * `lit` holds the light pixels inside the bounds so that a finite value can represent an image
  * that extends infinitely in every direction.
  */
final case class Image(
    lit: Set[Coordinate],
    background: Pixel,
    top: Int,
    bottom: Int,
    left: Int,
    right: Int,
)
end Image

/** The bit of one pixel of `image`, using `background` outside its bounds. */
private def pixelAt(image: Image, coordinate: Coordinate): Int =
  val inside = coordinate.row >= image.top && coordinate.row <= image.bottom &&
    coordinate.column >= image.left && coordinate.column <= image.right
  if !inside then pixelBit(image.background) else if image.lit.contains(coordinate) then 1 else 0

/** The 9-bit algorithm index of the 3x3 window centred on `centre`. */
private def windowIndex(image: Image, centre: Coordinate): Int = (for
  rowOffset <- -1 to 1
  columnOffset <- -1 to 1
yield pixelAt(image, Coordinate(centre.row + rowOffset, centre.column + columnOffset)))
  .foldLeft(0)((index, bit) => index * 2 + bit)

/** Apply the enhancement algorithm once, expanding the bounded region by one pixel. */
def enhanceOnce(table: EnhancementTable, image: Image): Image =
  val nextBackground = table.lookup(if image.background == Pixel.Dark then 0 else 511)
  val nextLit = (for
    row <- (image.top - 1) to (image.bottom + 1)
    column <- (image.left - 1) to (image.right + 1)
    if table.lookup(windowIndex(image, Coordinate(row, column))) == Pixel.Light
  yield Coordinate(row, column)).toSet
  Image(nextLit, nextBackground, image.top - 1, image.bottom + 1, image.left - 1, image.right + 1)
end enhanceOnce

/** Apply the enhancement algorithm `times` times. */
def enhance(table: EnhancementTable, image: Image, times: Int): Image = (1 to times)
  .foldLeft(image)((current, _) => enhanceOnce(table, current))

/** Count the light pixels of a finite image, or report an unbounded lit region. */
def litPixelCount(image: Image): Either[AocError, Int] = image.background match
  case Pixel.Dark  => Right(image.lit.size)
  case Pixel.Light =>
    Left(AocError.ValidationError("image is lit infinitely far outside its bounded region"))
