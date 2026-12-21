package aoc2022.day12

import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example = """Sabqponm
                          |abcryxxl
                          |accszExk
                          |acctuvwj
                          |abdefghi""".stripMargin

  private def parsed(input: String): Option[Heightmap] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(heightmap =>
        heightmap.rows == 5 && heightmap.columns == 8 && heightmap.start == Position(0, 0) &&
          heightmap.end == Position(2, 5) &&
          heightmap.heights.get(Position(0, 0)) == Some(Height(0)) &&
          heightmap.heights.get(Position(2, 5)) == Some(Height(25))
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "Sab\nabcry").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\nabc").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", example.replace("b", "B")).isLeft)
    ,
    test("parse rejects a missing start"):
      assertTrue(parse("test", example.replace("S", "a")).isLeft)
    ,
    test("parse rejects several starts"):
      assertTrue(parse("test", example.replace("b", "S")).isLeft)
    ,
    test("parse rejects a missing goal"):
      assertTrue(parse("test", example.replace("E", "z")).isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(31))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2) == Some(29))
    ,
    test("part2 returns no route when no lowest square reaches the goal"):
      assertTrue(parsed("Sb\nzE").flatMap(part2) == None)
    ,
    test("real input: part1"):
      for
        heightmap <- readFile("inputs/Day12.txt")
        result = part1(heightmap)
      yield assertTrue(result == Some(520))
    ,
    test("real input: part2"):
      for
        heightmap <- readFile("inputs/Day12.txt")
        result = part2(heightmap)
      yield assertTrue(result == Some(508)),
  )
  end spec

end Day12Test
