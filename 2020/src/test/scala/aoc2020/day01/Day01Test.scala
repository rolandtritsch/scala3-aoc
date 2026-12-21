package aoc2020.day01

import aoc2020.util.AocError
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example: String = Seq("1721", "979", "366", "299", "675", "1456").mkString("\n")

  def spec: Spec[Any, AocError] = suite("Day01")(
    test("parse reads non-negative entries") {
      val parsed = parse("test", example)
      val entries = parsed.toOption.map(_.expenses.map(expenseValue).toSeq)
      assertTrue(entries == Some(Seq(1721, 979, 366, 299, 675, 1456)))
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", " 1721 \n 299\n")
      val entries = parsed.toOption.map(_.expenses.map(expenseValue).toSeq)
      assertTrue(entries == Some(Seq(1721, 299)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "1721\n\n299").isLeft)),
    test("parse rejects a negative number")(assertTrue(parse("test", "-1\n299").isLeft)),
    test("parse rejects a non-numeric entry")(assertTrue(parse("test", "1721\nabc").isLeft)),
    test("parse rejects an out-of-range entry") {
      assertTrue(parse("test", "99999999999999999999").isLeft)
    },
    test("part1 matches the official example") {
      val result = parse("test", example).toOption.flatMap(part1)
      assertTrue(result == Some(514579))
    },
    test("part1 returns none when no pair sums to 2020") {
      val result = parse("test", "1\n2\n3").toOption.flatMap(part1)
      assertTrue(result.isEmpty)
    },
    test("part2 matches the official example") {
      val result = parse("test", example).toOption.flatMap(part2)
      assertTrue(result == Some(241861950))
    },
    test("part2 returns none when no triple sums to 2020") {
      val result = parse("test", "1\n2\n3").toOption.flatMap(part2)
      assertTrue(result.isEmpty)
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day01.txt")
        result = part1(input)
      yield assertTrue(result == Some(858496))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day01.txt")
        result = part2(input)
      yield assertTrue(result == Some(263819430))
    },
  )
  end spec

end Day01Test
