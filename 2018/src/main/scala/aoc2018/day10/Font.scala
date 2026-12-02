package aoc2018.day10

/** Glyph templates for the message font(s) used by Day10.
  *
  * The real input spells its message in a 6-column, 10-row font, while the worked example uses a
  * smaller 3-5 column, 8-row font. Each glyph is keyed by its rows joined into a single string, so
  * two letters that share a shape but differ in size are distinct keys that both resolve to the
  * same character.
  */
private[day10] val Font: Map[String, Char] = Map(
  // Real-input font (6 columns, 10 rows).
  letter('R')(""".####.
              |#....#
              |#.....
              |#.....
              |#.....
              |#..###
              |#....#
              |#....#
              |#...##
              |.###.#"""),
  letter('F')("""######
              |#.....
              |#.....
              |#.....
              |#####.
              |#.....
              |#.....
              |#.....
              |#.....
              |#....."""),
  letter('N')("""#....#
              |##...#
              |##...#
              |#.#..#
              |#.#..#
              |#..#.#
              |#..#.#
              |#...##
              |#...##
              |#....#"""),
  letter('K')("""#....#
              |#...#.
              |#..#..
              |#.#...
              |##....
              |##....
              |#.#...
              |#..#..
              |#...#.
              |#....#"""),
  letter('C')(""".####.
              |#....#
              |#.....
              |#.....
              |#.....
              |#.....
              |#.....
              |#.....
              |#....#
              |.####."""),
  letter('H')("""#....#
              |#....#
              |#....#
              |#....#
              |######
              |#....#
              |#....#
              |#....#
              |#....#
              |#....#"""),
  // Worked-example font (8 rows).
  letter('H')("""#...#
              |#...#
              |#...#
              |#####
              |#...#
              |#...#
              |#...#
              |#...#"""),
  letter('I')("""###
              |.#.
              |.#.
              |.#.
              |.#.
              |.#.
              |.#.
              |###"""),
)

private def letter(ch: Char)(glyph: String): (String, Char) = glyph.stripMargin.linesIterator
  .toVector.mkString("\n") -> ch
