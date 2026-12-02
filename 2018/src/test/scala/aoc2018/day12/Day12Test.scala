package aoc2018.day12

import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example = """initial state: #..#.#..##......###...###
                          |
                          |...## => #
                          |..#.. => #
                          |.#... => #
                          |.#.#. => #
                          |.#.## => #
                          |.##.. => #
                          |.#### => #
                          |#.#.# => #
                          |#.### => #
                          |##.#. => #
                          |##.## => #
                          |###.. => #
                          |###.# => #
                          |####. => #""".stripMargin

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse - rejects a missing initial-state line"):
      assertTrue(parse("sample", "...## => #\n").isLeft)
    ,
    test("parse - rejects an empty rule list"):
      assertTrue(parse("sample", "initial state: #\n").isLeft)
    ,
    test("parse - rejects a malformed rule"):
      assertTrue(parse("sample", "initial state: #\n\n## => #\n").isLeft)
    ,
    test("parse - rejects a malformed initial state"):
      assertTrue(parse("sample", "initial state: #x#\n\n##.#. => #\n").isLeft)
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right(325))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day12.txt").map(garden => assertTrue(part1(garden) == 2930))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day12.txt").map(garden => assertTrue(part2(garden) == 3099999999491L)),
  )
  end spec

end Day12Test
