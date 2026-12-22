package aoc2023.day24

import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val example: String = """19, 13, 30 @ -2,  1, -2
                                  |18, 19, 22 @ -1, -1, -2
                                  |20, 25, 34 @ -2, -2, -4
                                  |12, 31, 28 @ -1, -2, -1
                                  |20, 19, 15 @  1, -5, -3""".stripMargin

  private val exampleArea: TestArea = TestArea(7, 27)

  private def parsed(input: String): Option[Seq[Hailstone]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse reads the official example"):
      assertTrue(
        parsed(example).map(_.length) == Some(5),
        parsed(example).flatMap(_.headOption) ==
          Some(Hailstone(Position3(19, 13, 30), Velocity3(-2, 1, -2))),
        parsed(example).flatMap(_.lastOption) ==
          Some(Hailstone(Position3(20, 19, 15), Velocity3(1, -5, -3))),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing at sign"):
      assertTrue(parse("test", "19, 13, 30 -2, 1, -2").isLeft)
    ,
    test("parse rejects a position with too few fields"):
      assertTrue(parse("test", "19, 13 @ -2, 1, -2").isLeft)
    ,
    test("parse rejects a non-integer velocity"):
      assertTrue(parse("test", "19, 13, 30 @ -2, x, -2").isLeft)
    ,
    test("parse rejects a blank line"):
      assertTrue(parse("test", "19, 13, 30 @ -2, 1, -2\n\n20, 19, 15 @ 1, -5, -3").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1(_, exampleArea)) == Some(2L))
    ,
    test("part1 ignores parallel paths"):
      assertTrue(
        parse("test", "0, 0, 0 @ 1, 0, 0\n0, 1, 0 @ 1, 0, 0").toOption
          .map(part1(_, TestArea(0, 10))) == Some(0L)
      )
    ,
    test("part1 ignores intersections in the past"):
      assertTrue(
        parse("test", "5, 0, 0 @ 1, 0, 0\n0, -5, 0 @ 0, 1, 0").toOption
          .map(part1(_, TestArea(0, 10))) == Some(0L)
      )
    ,
    test("part1 ignores intersections outside the test area"):
      assertTrue(
        parse("test", "0, 0, 0 @ 1, 0, 0\n20, -1, 0 @ 0, 1, 0").toOption
          .map(part1(_, TestArea(0, 10))) == Some(0L)
      )
    ,
    test("part1 includes intersections on the test area boundary"):
      assertTrue(
        parse("test", "0, 0, 0 @ 1, 0, 0\n10, -1, 0 @ 0, 1, 0").toOption
          .map(part1(_, TestArea(0, 10))) == Some(1L)
      )
    ,
    test("part1 handles negative determinants"):
      assertTrue(
        parse("test", "10, 0, 0 @ -1, 0, 0\n0, -1, 0 @ 0, 1, 0").toOption
          .map(part1(_, TestArea(0, 10))) == Some(1L)
      )
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2) == Some(47L))
    ,
    test("part2 solves a small hailstones example"):
      assertTrue(
        parse("test", "2, 2, 2 @ 0, 0, 0\n3, 0, 1 @ 0, 1, 0\n1, 2, 0 @ 1, 0, 0").toOption
          .flatMap(part2) == Some(6L)
      )
    ,
    test("part2 returns none when the rock path is underdetermined"):
      assertTrue(
        parse("test", "2, 2, 2 @ 0, 0, 0\n3, 0, 1 @ 0, 1, 0").toOption.flatMap(part2) == None
      )
    ,
    test("real input: part1"):
      for
        hailstones <- readFile("inputs/Day24.txt")
        result = part1(hailstones, defaultTestArea)
      yield assertTrue(result == 15262L)
    ,
    test("real input: part2"):
      for
        hailstones <- readFile("inputs/Day24.txt")
        result = part2(hailstones)
      yield assertTrue(result == Some(695832176624149L)),
  )
  end spec

end Day24Test
