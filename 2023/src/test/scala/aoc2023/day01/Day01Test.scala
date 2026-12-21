package aoc2023.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example: String = """1abc2
pqr3stu8vwx
a1b2c3d4e5f
treb7uchet"""

  private def parsed(input: String): Option[Seq[Calibration]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(_.map(calibrationValue) == Seq(12, 38, 15, 77)))
    ,
    test("parse reads the first and last digits"):
      assertTrue(parsed(example).flatMap(_.headOption) == Some(Calibration(Digit.One, Digit.Two)))
    ,
    test("parse repeats a single digit as both outer digits"):
      assertTrue(
        parsed("treb7uchet").flatMap(_.headOption) == Some(Calibration(Digit.Seven, Digit.Seven))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts blank lines around digits"):
      assertTrue(parse("test", "\n1abc2\n\n").exists(_.map(calibrationValue) == Seq(12)))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without a digit")(assertTrue(parse("test", "abcdef").isLeft)),
    test("parse rejects non-ASCII digits"):
      assertTrue(parse("test", "abc" + "\u0661" + "def").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(142L))
    ,
    test("real input: part1"):
      for
        calibrations <- readFile("inputs/Day01.txt")
        result = part1(calibrations)
      yield assertTrue(result == 55090L),
  )
  end spec

end Day01Test
