package aoc2022.day15

import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val example = """Sensor at x=2, y=18: closest beacon is at x=-2, y=15
                          |Sensor at x=9, y=16: closest beacon is at x=10, y=16
                          |Sensor at x=13, y=2: closest beacon is at x=15, y=3
                          |Sensor at x=12, y=14: closest beacon is at x=10, y=16
                          |Sensor at x=10, y=20: closest beacon is at x=10, y=16
                          |Sensor at x=14, y=17: closest beacon is at x=10, y=16
                          |Sensor at x=8, y=7: closest beacon is at x=2, y=10
                          |Sensor at x=2, y=0: closest beacon is at x=2, y=10
                          |Sensor at x=0, y=11: closest beacon is at x=2, y=10
                          |Sensor at x=20, y=14: closest beacon is at x=25, y=17
                          |Sensor at x=17, y=20: closest beacon is at x=21, y=22
                          |Sensor at x=16, y=7: closest beacon is at x=15, y=3
                          |Sensor at x=14, y=3: closest beacon is at x=15, y=3
                          |Sensor at x=20, y=1: closest beacon is at x=15, y=3""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day15")(
    test("parse reads the official example sensors"):
      assertTrue(parsed(example).exists(_.sensors.size == 14))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a malformed line"):
      assertTrue(parse("test", "Sensor at 2, 18: closest beacon is at -2, 15").isLeft)
    ,
    test("parse rejects a line missing the beacon"):
      assertTrue(parse("test", "Sensor at x=2, y=18").isLeft)
    ,
    test("mergeSpans combines overlapping and adjacent spans"):
      val spans = Seq(Span(5, 7), Span(0, 2), Span(3, 4), Span(10, 10))
      assertTrue(mergeSpans(spans) == Seq(Span(0, 7), Span(10, 10)))
    ,
    test("countCoveredOnRow matches the official example at y=10"):
      assertTrue(parsed(example).map(countCoveredOnRow(_, 10L)) == Some(26L))
    ,
    test("countCoveredOnRow excludes a known beacon on the row"):
      val input = "Sensor at x=0, y=0: closest beacon is at x=2, y=0"
      assertTrue(parsed(input).map(countCoveredOnRow(_, 0L)) == Some(4L))
    ,
    test("distressBeacon finds the official example position"):
      assertTrue(parsed(example).flatMap(distressBeacon(_, 20L)) == Some(Position(14, 11)))
    ,
    test("tuningFrequency matches the official example"):
      assertTrue(
        parsed(example).flatMap(distressBeacon(_, 20L)).map(tuningFrequency) == Some(56000011L)
      )
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day15.txt") yield assertTrue(part1(input) == 5112034L)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day15.txt")
      yield assertTrue(part2(input) == Some(13172087230812L)),
  )
  end spec

end Day15Test
