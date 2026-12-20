package aoc2020.day09

import aoc2020.util.AocError
import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "35",
    "20",
    "15",
    "25",
    "47",
    "40",
    "62",
    "55",
    "65",
    "95",
    "102",
    "117",
    "150",
    "182",
    "127",
    "219",
    "299",
    "277",
    "309",
    "576",
  ).mkString("\n")

  def spec: Spec[Any, AocError] = suite("Day09")(
    test("parse reads numbers in transmission order") {
      val parsed = parse("test", "35\n20\n127\n")
      assertTrue(
        parsed.toOption.map(input => input.numbers.map(xmasNumberValue).toSeq) ==
          Some(Seq(35L, 20L, 127L))
      )
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", "  35  \n\t20\n")
      assertTrue(parsed.toOption.exists(_.numbers.length == 2))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "35\n\n20").isLeft)),
    test("parse rejects a negative number")(assertTrue(parse("test", "-35").isLeft)),
    test("parse rejects a non-numeric line")(assertTrue(parse("test", "35x").isLeft)),
    test("parse rejects an out-of-range number") {
      assertTrue(parse("test", "99999999999999999999").isLeft)
    },
    test("firstInvalid matches the official example with a preamble of 5") {
      val result = parse("test", example).toOption
        .map(input => firstInvalid(input.numbers, 5).map(xmasNumberValue))
      assertTrue(result == Some(Some(127L)))
    },
    test("firstInvalid returns None when every number after the preamble is valid") {
      val parsed = parse("test", "1\n2\n3\n4").toOption.map(input => firstInvalid(input.numbers, 3))
      assertTrue(parsed == Some(None))
    },
    test("firstInvalid requires two different values to sum to the number") {
      // Preamble window 1, 2, 3: 2 would need 1+1, so it has no valid pair.
      val parsed = parse("test", "1\n2\n3\n2").toOption
        .map(input => firstInvalid(input.numbers, 3).map(xmasNumberValue))
      assertTrue(parsed == Some(Some(2L)))
    },
    test("firstInvalid accepts any two different values in the window") {
      val parsed = parse("test", "1\n3\n4\n7").toOption
        .map(input => firstInvalid(input.numbers, 3).map(xmasNumberValue))
      assertTrue(parsed == Some(None))
    },
    test("weakness matches the official example") {
      val parsed = parse("test", example).toOption.map(input => weakness(input.numbers, 127L))
      assertTrue(parsed == Some(Some(62L)))
    },
    test("weakness requires at least two numbers") {
      val parsed = parse("test", "5\n1\n2").toOption.map(input => weakness(input.numbers, 5L))
      assertTrue(parsed == Some(None))
    },
    test("weakness returns None when no contiguous range sums to the target") {
      val parsed = parse("test", "1\n2\n3\n4").toOption.map(input => weakness(input.numbers, 20L))
      assertTrue(parsed == Some(None))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day09.txt")
        result = part1(input).map(xmasNumberValue)
      yield assertTrue(result == Some(85848519L))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day09.txt")
        result = part2(input)
      yield assertTrue(result == Some(13414198L))
    },
  )
  end spec

end Day09Test
