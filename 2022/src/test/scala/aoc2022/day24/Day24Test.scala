package aoc2022.day24

import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val example = """#.#####
                          |#.....#
                          |#>....#
                          |#.....#
                          |#...v.#
                          |#.....#
                          |#####.#""".stripMargin

  private val complex = """#.######
                          |#>>.<^<#
                          |#.<..<<#
                          |#>v.><>#
                          |#<^v^^>#
                          |######.#""".stripMargin

  private def parsed(input: String): Option[Valley] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse reads the official example walls, openings, and blizzards"):
      assertTrue(parsed(example).exists(valley =>
        valley.rows == 7 && valley.columns == 7 && valley.entrance == Position(0, 1) &&
          valley.exit == Position(6, 5) &&
          valley.blizzards ==
          Seq(Blizzard(Position(2, 1), Direction.Right), Blizzard(Position(4, 4), Direction.Down))
      ))
    ,
    test("parse reads the complex example blizzards"):
      assertTrue(parsed(complex).exists(_.blizzards.size == 19))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "#.#####\n#....#\n#####.#").isLeft)
    ,
    test("parse rejects a map with no interior row"):
      assertTrue(parse("test", "#.#\n#.#").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", example.replace("v", "x")).isLeft)
    ,
    test("parse rejects a wall inside the valley"):
      assertTrue(parse("test", "#.#####\n#.#...#\n#.....#\n#####.#").isLeft)
    ,
    test("parse rejects a missing top opening"):
      assertTrue(parse("test", example.replaceFirst("#\\.", "##")).isLeft)
    ,
    test("parse rejects a top opening that is not ground"):
      assertTrue(parse("test", example.replaceFirst("#\\.", "#>")).isLeft)
    ,
    test("parse rejects an opening in a side wall"):
      assertTrue(parse("test", "#.#####\n......#\n#>....#\n#.....#\n#####.#").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(complex).flatMap(part1) == Some(18))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(complex).flatMap(part2) == Some(54))
    ,
    test("real input: part1"):
      for valley <- readFile("inputs/Day24.txt") yield assertTrue(part1(valley) == Some(221))
    ,
    test("real input: part2"):
      for valley <- readFile("inputs/Day24.txt") yield assertTrue(part2(valley) == Some(739)),
  )
  end spec

end Day24Test
