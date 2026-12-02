package aoc2018.day06

import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example = """1, 1
                          |1, 6
                          |8, 3
                          |3, 4
                          |5, 5
                          |8, 9
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse - rejects malformed coordinates"):
      assertTrue(
        Seq("not a coordinate", "1", "1, 2, 3", "-1, 2", "1, -2", "a, b", "1,")
          .forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - rejects an empty coordinate list"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right(17))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day06.txt").map(points => assertTrue(part1(points) == 4829))
    ,
    test("part2 - example"):
      assertTrue(parse("sample", example).map(points => regionSize(points, 32)) == Right(16))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day06.txt").map(points => assertTrue(part2(points) == 46966)),
  )
  end spec

end Day06Test
