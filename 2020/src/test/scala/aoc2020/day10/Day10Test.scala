package aoc2020.day10

import aoc2020.util.AocError
import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val exampleSmall: String =
    Seq("16", "10", "15", "5", "1", "11", "7", "19", "6", "12", "4").mkString("\n")

  private val exampleLarge: String = Seq(
    "28",
    "33",
    "18",
    "42",
    "31",
    "14",
    "46",
    "20",
    "48",
    "47",
    "24",
    "23",
    "49",
    "45",
    "19",
    "38",
    "39",
    "11",
    "1",
    "32",
    "25",
    "35",
    "8",
    "17",
    "7",
    "9",
    "4",
    "2",
    "34",
    "10",
    "3",
  ).mkString("\n")

  def spec: Spec[Any, AocError] = suite("Day10")(
    test("parse reads adapter ratings") {
      val parsed = parse("test", exampleSmall).flatMap(input => validate("test", input))
      val ratings = parsed.toOption.map(_.adapters.map(joltageValue))
      assertTrue(ratings == Some(Seq(16, 10, 15, 5, 1, 11, 7, 19, 6, 12, 4)))
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", "  1  \n\t3\n")
      assertTrue(parsed.toOption.exists(_.adapters.map(joltageValue) == Seq(1, 3)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "1\n\n3").isLeft)),
    test("parse rejects a non-numeric rating")(assertTrue(parse("test", "1\nx").isLeft)),
    test("parse rejects a negative rating")(assertTrue(parse("test", "-1").isLeft)),
    test("parse rejects a zero rating")(assertTrue(parse("test", "0").isLeft)),
    test("validate rejects duplicate ratings") {
      val parsed = parse("test", "1\n2\n2")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("validate rejects a gap wider than three jolts") {
      val parsed = parse("test", "1\n5")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("validate rejects an adapter unreachable from the outlet") {
      val parsed = parse("test", "4")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("part1 matches the small official example") {
      val result = parse("test", exampleSmall).flatMap(input => validate("test", input)).toOption
        .map(part1)
      assertTrue(result == Some(35))
    },
    test("part1 matches the large official example") {
      val result = parse("test", exampleLarge).flatMap(input => validate("test", input)).toOption
        .map(part1)
      assertTrue(result == Some(220))
    },
    test("part2 matches the small official example") {
      val result = parse("test", exampleSmall).flatMap(input => validate("test", input)).toOption
        .map(part2)
      assertTrue(result == Some(BigInt(8)))
    },
    test("part2 matches the large official example") {
      val result = parse("test", exampleLarge).flatMap(input => validate("test", input)).toOption
        .map(part2)
      assertTrue(result == Some(BigInt(19208)))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day10.txt")
        result = part1(input)
      yield assertTrue(result == 2664)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day10.txt")
        result = part2(input)
      yield assertTrue(result == BigInt(148098383347712L))
    },
  )
  end spec

end Day10Test
