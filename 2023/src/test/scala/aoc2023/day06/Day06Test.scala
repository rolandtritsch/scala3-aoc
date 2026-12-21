package aoc2023.day06

import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example: String = """Time:      7  15   30
Distance:  9  40  200"""

  private def parsed(input: String): Option[Seq[Race]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse reads the official example"):
      assertTrue(parsed(example).contains(Seq(Race(7, 9), Race(15, 40), Race(30, 200))))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts extra spacing around numbers"):
      assertTrue(parse("test", "Time:   7    15\nDistance:  9   40").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a single line")(assertTrue(parse("test", "Time: 7 15").isLeft)),
    test("parse rejects an extra line"):
      assertTrue(parse("test", s"$example\nExtra: 1").isLeft)
    ,
    test("parse rejects a missing label"):
      assertTrue(parse("test", "Time: 7\nDistance2: 9").isLeft)
    ,
    test("parse rejects no numbers after the label"):
      assertTrue(parse("test", "Time:   \nDistance: 9").isLeft)
    ,
    test("parse rejects a non-numeric token"):
      assertTrue(parse("test", "Time: 7 x\nDistance: 9 2").isLeft)
    ,
    test("parse rejects a negative number"):
      assertTrue(parse("test", "Time: 7\nDistance: -9").isLeft)
    ,
    test("parse rejects mismatched counts"):
      assertTrue(parse("test", "Time: 7 15\nDistance: 9").isLeft)
    ,
    test("parse rejects a zero race time"):
      assertTrue(parse("test", "Time: 0\nDistance: 9").isLeft)
    ,
    test("waysToBeat matches the official example"):
      assertTrue(
        Seq(Race(7, 9) -> 4L, Race(15, 40) -> 8L, Race(30, 200) -> 9L)
          .forall((race, expected) => waysToBeat(race) == expected)
      )
    ,
    test("waysToBeat ignores holds that only tie the record"):
      assertTrue(waysToBeat(Race(2, 1)) == 0L)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(288L))
    ,
    test("real input: part1"):
      for
        races <- readFile("inputs/Day06.txt")
        result = part1(races)
      yield assertTrue(result == 2269432L),
  )
  end spec

end Day06Test
