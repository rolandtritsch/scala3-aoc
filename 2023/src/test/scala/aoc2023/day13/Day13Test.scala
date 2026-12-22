package aoc2023.day13

import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example: String = """#.##..##.
                                  |..#.##.#.
                                  |##......#
                                  |##......#
                                  |..#.##.#.
                                  |..##..##.
                                  |#.#.##.#.
                                  |
                                  |#...##..#
                                  |#....#..#
                                  |..##..###
                                  |#####.##.
                                  |#####.##.
                                  |..##..###
                                  |#....#..#""".stripMargin

  private def parsed(input: String): Option[Seq[Pattern]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day13")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists { patterns =>
        patterns.length == 2 && patterns.headOption.exists(_.rows.length == 7) &&
        patterns.lastOption.exists(_.rows.length == 7)
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse collapses blank lines between patterns"):
      assertTrue(parsed("#.\n\n\n#.").exists(_.length == 2))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects whitespace-only input")(assertTrue(parse("test", "  \n\n").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "#.\n#..").isLeft)
    ,
    test("parse rejects an invalid cell"):
      assertTrue(parse("test", "#?\n#.").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(405L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(400L))
    ,
    test("real input: part1"):
      for
        patterns <- readFile("inputs/Day13.txt")
        result = part1(patterns)
      yield assertTrue(result == 35538L)
    ,
    test("real input: part2"):
      for
        patterns <- readFile("inputs/Day13.txt")
        result = part2(patterns)
      yield assertTrue(result == 30442L),
  )
  end spec

end Day13Test
