package aoc2023.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example: String = """...........
                                  |.....###.#.
                                  |.###.##..#.
                                  |..#.#...#..
                                  |....#.#....
                                  |.##..S####.
                                  |.##..#...#.
                                  |.......##..
                                  |.##.#.####.
                                  |.##..##.##.
                                  |...........""".stripMargin

  private def parsed(input: String): Option[Garden] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day21")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(garden =>
        garden.rows == 11 && garden.columns == 11 && garden.start == Position(5, 5) &&
          tileAt(garden, Position(0, 0)) == Some(Tile.Plot) &&
          tileAt(garden, Position(1, 5)) == Some(Tile.Rock) &&
          tileAt(garden, Position(5, 5)) == Some(Tile.Plot)
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "#.#\n#.#\n##").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\n#.#").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", "#S#\n#X#\n#.#").isLeft)
    ,
    test("parse rejects a missing start"):
      assertTrue(parse("test", "###\n#.#\n#.#").isLeft)
    ,
    test("parse rejects several starts"):
      assertTrue(parse("test", "S#S\n#.#\n#.#").isLeft)
    ,
    test("reachableCount starts at one plot for zero steps"):
      assertTrue(parsed(example).map(reachableCount(_, 0)) == Some(1))
    ,
    test("reachableCount matches the official example in 6 steps"):
      assertTrue(parsed(example).map(reachableCount(_, 6)) == Some(16))
    ,
    test("reachableCountInfinite matches the official example in 6 steps"):
      assertTrue(parsed(example).map(reachableCountInfinite(_, 6)) == Some(16L))
    ,
    test("real input: part1"):
      for
        garden <- readFile("inputs/Day21.txt")
        result = part1(garden)
      yield assertTrue(result == 3585)
    ,
    test("real input: part2"):
      for
        garden <- readFile("inputs/Day21.txt")
        result = part2(garden)
      yield assertTrue(result == 597102953699891L),
  )
  end spec

end Day21Test
