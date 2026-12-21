package aoc2021.day05

import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = """0,9 -> 5,9
                          |8,0 -> 0,8
                          |9,4 -> 3,4
                          |2,2 -> 2,1
                          |7,0 -> 7,4
                          |6,4 -> 2,0
                          |0,9 -> 2,9
                          |3,4 -> 1,4
                          |0,0 -> 8,8
                          |5,5 -> 8,2""".stripMargin

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse reads the official example segments"):
      val expected = Seq(
        Segment(Point(0, 9), Point(5, 9)),
        Segment(Point(8, 0), Point(0, 8)),
        Segment(Point(9, 4), Point(3, 4)),
        Segment(Point(2, 2), Point(2, 1)),
        Segment(Point(7, 0), Point(7, 4)),
        Segment(Point(6, 4), Point(2, 0)),
        Segment(Point(0, 9), Point(2, 9)),
        Segment(Point(3, 4), Point(1, 4)),
        Segment(Point(0, 0), Point(8, 8)),
        Segment(Point(5, 5), Point(8, 2)),
      )
      val segments = parse("test", example).toOption.map(_.segments)
      assertTrue(segments == Some(expected))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing arrow")(assertTrue(parse("test", "0,9 5,9").isLeft)),
    test("parse rejects a malformed point")(assertTrue(parse("test", "0,9 -> 5").isLeft)),
    test("parse rejects a non-numeric coordinate")(assertTrue(parse("test", "0,x -> 5,9").isLeft)),
    test("parse rejects a negative coordinate")(assertTrue(parse("test", "-1,9 -> 5,9").isLeft)),
    test("parse rejects a blank line")(assertTrue(
      parse("test", "0,9 -> 5,9\n\n1,1 -> 2,2").isLeft
    )),
    test("parse rejects a segment that is not horizontal, vertical, or 45 degrees")(assertTrue(
      parse("test", "0,0 -> 2,3").isLeft
    )),
    test("parse accepts a 45-degree diagonal segment"):
      val segments = parse("test", "1,1 -> 3,3").toOption.map(_.segments)
      assertTrue(segments == Some(Seq(Segment(Point(1, 1), Point(3, 3)))))
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 5))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 12))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day05.txt")
        result = part1(input)
      yield assertTrue(result == 5585)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day05.txt")
        result = part2(input)
      yield assertTrue(result == 17193),
  )
  end spec

end Day05Test
