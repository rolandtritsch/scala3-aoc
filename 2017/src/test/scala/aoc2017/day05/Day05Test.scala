package aoc2017.day05

import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val part1Answer = 372139

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid offset sequence"):
      assertTrue(
        parse("sample", "0\n3\n0\n1\n-3").map(_.offsets.map(_.value)) == Right(Seq(0, 3, 0, 1, -3))
      )
    ,
    test("part1 - example from problem"):
      assertTrue(part1(Input(Seq(0, 3, 0, 1, -3).map(Offset(_).toOption.get))) == 5)
    ,
    test("readFile - test"):
      readFile("inputs/Day05.txt")
        .map(obtained => assertTrue(obtained.offsets.take(5).map(_.value) == Seq(0, 1, 0, 0, 1)))
    ,
    test("part1 - real input"):
      readFile("inputs/Day05.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example from problem"):
      assertTrue(part2(Input(Seq(0, 3, 0, 1, -3).map(Offset(_).toOption.get))) == 10)
    ,
    test("part2 - real input"):
      readFile("inputs/Day05.txt").map(input => assertTrue(part2(input) == 29629538)),
  )
  end spec

end Day05Test
