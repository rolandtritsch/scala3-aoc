package aoc2021.day20

/** A single light or dark pixel of an image. */
enum Pixel:
  case Dark, Light

private[day20] def pixelBit(pixel: Pixel): Int = pixel match
  case Pixel.Dark  => 0
  case Pixel.Light => 1

private[day20] def parsePixel(symbol: Char): Option[Pixel] = PartialFunction.condOpt(symbol) {
  case '.' => Pixel.Dark
  case '#' => Pixel.Light
}
