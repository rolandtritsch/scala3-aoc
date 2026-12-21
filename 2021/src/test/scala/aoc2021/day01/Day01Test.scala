package aoc2021.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example = """199
                          |200
                          |208
                          |210
                          |200
                          |207
                          |240
                          |269
                          |260
                          |263""".stripMargin

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse reads the official example depths"):
      val measurements = parse("test", example).toOption.map(_.measurements.map(depthValue))
      assertTrue(measurements == Some(Seq(199, 200, 208, 210, 200, 207, 240, 269, 260, 263)))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a non-numeric line")(assertTrue(parse("test", "199\nx").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "199\n\n200").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 7))
    ,
    test("part1 returns zero for a single measurement"):
      assertTrue(parse("test", "199").toOption.exists(input => part1(input) == 0))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day01.txt")
        result = part1(input)
      yield assertTrue(result == 1616),
  )
  end spec

end Day01Test
