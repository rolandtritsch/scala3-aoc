package aoc2019.day08

/** Decode the image by stacking layers: the first non-transparent pixel (not '2') from the front
  * determines each position's final value. '0' is black, '1' is white, '2' is transparent. Render
  * the final image as a string of rows, where white pixels are '#' and black pixels are ' '.
  */
def part2(image: Image): String =
  val pixels = (0 until LayerSize)
    .map(i => image.layers.iterator.map(layer => layer(i)).find(_ != '2').getOrElse('2'))
  pixels.grouped(ImageWidth).map(_.map { case '0' => '.'; case '1' => '#'; case _ => '?' }.mkString)
    .mkString("\n")
