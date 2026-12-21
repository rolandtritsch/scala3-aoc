package aoc2021.day15

import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val example = """1163751742
                          |1381373672
                          |2136511328
                          |3694931569
                          |7463417111
                          |1319128137
                          |1359912421
                          |3125421639
                          |1293138521
                          |2311944581""".stripMargin

  private def riskValues(input: Input): Seq[Seq[Int]] = input.grid.map(_.map(riskLevelValue))

  def spec: Spec[Any, Any] = suite("Day15")(
    test("parse accepts a rectangular grid of digits"):
      val firstRow = parse("test", example).toOption.flatMap(input => riskValues(input).lift(0))
      assertTrue(firstRow == Some(Seq(1, 1, 6, 3, 7, 5, 1, 7, 4, 2)))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty row")(assertTrue(parse("test", "12\n\n34").isLeft)),
    test("parse rejects a non-digit")(assertTrue(parse("test", "12\n3x").isLeft)),
    test("parse rejects rows of different lengths")(assertTrue(parse("test", "12\n345").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 40))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 315))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day15.txt")
        result = part1(input)
      yield assertTrue(result == 811)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day15.txt")
        result = part2(input)
      yield assertTrue(result == 3012),
  )
  end spec

end Day15Test
