package aoc2022.day10

import aoc2022.util.AocError

private val ScreenWidth = 40
private val ScreenHeight = 6
private val LetterWidth = 5
private val SpriteHalfWidth = 1

/** Known 5x6 capital letters this display font can draw. */
private val Glyphs = Map(
  Seq("###..", "#..#.", "###..", "#..#.", "#..#.", "###..") -> 'B',
  Seq("####.", "#....", "###..", "#....", "#....", "####.") -> 'E',
  Seq(".##..", "#..#.", "#....", "#.##.", "#..#.", ".###.") -> 'G',
  Seq("#..#.", "#.#..", "##...", "#.#..", "#.#..", "#..#.") -> 'K',
  Seq("###..", "#..#.", "#..#.", "###..", "#....", "#....") -> 'P',
  Seq("####.", "...#.", "..#..", ".#...", "#....", "####.") -> 'Z',
)

/** Render the cycles as CRT rows, lighting the pixel under the three-wide sprite. */
def renderCrt(input: Input): Seq[String] = cycleXValues(input.instructions).zipWithIndex
  .grouped(ScreenWidth).map { row =>
    row.map { case (x, index) =>
      if math.abs(index % ScreenWidth - x) <= SpriteHalfWidth then '#' else '.'
    }.mkString
  }.toSeq
end renderCrt

/** Decode the eight capital letters the CRT displays after the program completes. */
def part2(input: Input): Either[AocError, String] =
  val display = renderCrt(input).take(ScreenHeight)
  if display.length < ScreenHeight || display.exists(_.length < ScreenWidth) then
    Left(AocError.ValidationError("Day10 program does not draw a full 40x6 CRT image"))
  else
    (0 until ScreenWidth by LetterWidth).foldLeft[Either[AocError, String]](Right("")) {
      case (Right(letters), leftEdge) => decodeGlyph(glyphAt(display, leftEdge))
          .map(letter => letters :+ letter)
      case (error @ Left(_), _) => error
    }
end part2

private def glyphAt(display: Seq[String], leftEdge: Int): Seq[String] = display
  .map(_.slice(leftEdge, leftEdge + LetterWidth))

private def decodeGlyph(glyph: Seq[String]): Either[AocError, Char] = Glyphs.get(glyph)
  .toRight(AocError.ValidationError("Day10 CRT image contains an unrecognized 5x6 glyph"))
