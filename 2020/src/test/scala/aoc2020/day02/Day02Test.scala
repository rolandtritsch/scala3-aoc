package aoc2020.day02

import aoc2020.util.AocError
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example: String = "1-3 a: abcde\n1-3 b: cdefg\n2-9 c: ccccccccc"

  private def parsedEntries(input: String): Option[Seq[(Int, Int, Char, String)]] =
    parse("test", input).toOption.map { parsed =>
      parsed.entries.map { entry =>
        val (minimum, maximum) = countRangeBounds(entry.policy.range)
        (minimum, maximum, letterValue(entry.policy.letter), entry.password)
      }
    }
  end parsedEntries

  def spec: Spec[Any, AocError] = suite("Day02")(
    test("parse reads policies and passwords into domain values") {
      assertTrue(
        parsedEntries(example) ==
          Some(Seq((1, 3, 'a', "abcde"), (1, 3, 'b', "cdefg"), (2, 9, 'c', "ccccccccc")))
      )
    },
    test("parse ignores surrounding whitespace and a trailing newline") {
      assertTrue(parsedEntries("  1-3 a: abcde  \n") == Some(Seq((1, 3, 'a', "abcde"))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line") {
      assertTrue(parse("test", "1-3 a: abcde\n\n2-9 c: ccccccccc").isLeft)
    },
    test("parse rejects a line without a colon")(assertTrue(parse("test", "1-3 a abcde").isLeft)),
    test("parse rejects a non-numeric minimum")(assertTrue(parse("test", "x-3 a: abcde").isLeft)),
    test("parse rejects a non-numeric maximum")(assertTrue(parse("test", "1-x a: abcde").isLeft)),
    test("parse rejects a reversed range")(assertTrue(parse("test", "3-1 a: abcde").isLeft)),
    test("parse rejects a multi-character letter") {
      assertTrue(parse("test", "1-3 ab: abcde").isLeft)
    },
    test("parse rejects an empty password")(assertTrue(parse("test", "1-3 a:").isLeft)),
    test("parse rejects whitespace inside a password") {
      assertTrue(parse("test", "1-3 a: abc de").isLeft)
    },
    test("part1 matches the official example") {
      val result = parse("test", example).toOption.map(part1)
      assertTrue(result == Some(2))
    },
    test("part1 treats both range bounds as inclusive") {
      val result = parse("test", "2-2 a: aa\n2-2 a: aaa\n2-2 a: a").toOption.map(part1)
      assertTrue(result == Some(1))
    },
    test("part2 matches the official example") {
      val result = parse("test", example).toOption.map(part2)
      assertTrue(result == Some(1))
    },
    test("part2 requires exactly one position to match") {
      val input = "1-3 a: aab\n1-3 a: baa\n1-3 a: aaa\n1-3 a: bbb"
      val result = parse("test", input).toOption.map(part2)
      assertTrue(result == Some(2))
    },
    test("part2 treats positions beyond the password as absent") {
      val result = parse("test", "1-9 a: a\n2-9 a: a").toOption.map(part2)
      assertTrue(result == Some(1))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day02.txt")
        result = part1(input)
      yield assertTrue(result == 666)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day02.txt")
        result = part2(input)
      yield assertTrue(result == 670)
    },
  )
  end spec

end Day02Test
