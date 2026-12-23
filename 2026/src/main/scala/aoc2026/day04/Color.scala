package aoc2026.day04

/** One of the six colors a barcode can name. */
enum Color:
  case Red, Orange, Yellow, Green, Blue, Violet
end Color

/** The color each barcode letter names. */
private val colorsByLetter: Map[Char, Color] = Map(
  'r' -> Color.Red,
  'o' -> Color.Orange,
  'y' -> Color.Yellow,
  'g' -> Color.Green,
  'b' -> Color.Blue,
  'v' -> Color.Violet,
)

/** The color a barcode letter names, or `None` for any other letter. */
def colorFromLetter(letter: Char): Option[Color] = colorsByLetter.get(letter)

/** Every color a legible barcode cell can name. */
val allColors: Seq[Color] = Color.values.toSeq
