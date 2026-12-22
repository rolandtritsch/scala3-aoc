package aoc2023.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example: String = """1abc2
pqr3stu8vwx
a1b2c3d4e5f
treb7uchet"""

  private val partTwoExample: String = """two1nine
eightwothree
abcone2threexyz
xtwone3four
4nineeightseven2
zoneight234
7pqrstsixteen"""

  private def parsed(input: String): Option[Seq[CalibrationLine]] = parse("test", input).toOption

  private def numerals(occurrences: Seq[DigitOccurrence]): Seq[DigitOccurrence] = occurrences
    .filter(_.form == DigitForm.Numeral)

  private def numeralCalibrations(input: String): Option[Seq[Calibration]] = parsed(input)
    .map(_.flatMap(line => calibrationFrom(numerals(line.occurrences))))

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse reads the official example"):
      assertTrue(
        numeralCalibrations(example).exists(_.map(calibrationValue) == Seq(12, 38, 15, 77))
      )
    ,
    test("parse reads the first and last digits"):
      assertTrue(
        numeralCalibrations(example).flatMap(_.headOption) ==
          Some(Calibration(Digit.One, Digit.Two))
      )
    ,
    test("parse repeats a single digit as both outer digits"):
      assertTrue(
        numeralCalibrations("treb7uchet").flatMap(_.headOption) ==
          Some(Calibration(Digit.Seven, Digit.Seven))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts blank lines around digits"):
      assertTrue(numeralCalibrations("\n1abc2\n\n").exists(_.map(calibrationValue) == Seq(12)))
    ,
    test("parse accepts a line with only spelled-out digits"):
      assertTrue(parse("test", "eightwothree").isRight)
    ,
    test("parse recognizes spelled-out digits in reading order"):
      assertTrue(
        parsed("two1nine").flatMap(_.headOption).map(_.occurrences.map(o => (o.digit, o.form))) ==
          Some(Seq(
            (Digit.Two, DigitForm.Word),
            (Digit.One, DigitForm.Numeral),
            (Digit.Nine, DigitForm.Word),
          ))
      )
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without a digit")(assertTrue(parse("test", "abcdef").isLeft)),
    test("parse rejects non-ASCII digits"):
      assertTrue(parse("test", "abc" + "\u0661" + "def").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(142L))
    ,
    test("part1 uses only decimal numerals"):
      assertTrue(parsed("two1nine").flatMap(part1) == Some(11L))
    ,
    test("part1 fails when a line has only spelled-out digits"):
      assertTrue(parsed("eightwothree").flatMap(part1).isEmpty)
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(partTwoExample).flatMap(part2) == Some(281L))
    ,
    test("part2 resolves overlapping spelled-out digits"):
      assertTrue(
        Seq("oneight" -> 18L, "twone" -> 21L, "sevenine" -> 79L, "eighthree" -> 83L)
          .forall { case (line, expected) => parsed(line).flatMap(part2) == Some(expected) }
      )
    ,
    test("real input: part1"):
      for
        lines <- readFile("inputs/Day01.txt")
        result = part1(lines)
      yield assertTrue(result == Some(55090L))
    ,
    test("real input: part2"):
      for
        lines <- readFile("inputs/Day01.txt")
        result = part2(lines)
      yield assertTrue(result == Some(54845L)),
  )
  end spec

end Day01Test
