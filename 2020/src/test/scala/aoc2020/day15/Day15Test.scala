package aoc2020.day15

import aoc2020.util.AocError
import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val part1Examples = Seq(
    ("0,3,6", 436),
    ("1,3,2", 1),
    ("2,1,3", 10),
    ("1,2,3", 27),
    ("2,3,1", 78),
    ("3,2,1", 438),
    ("3,1,2", 1836),
  )

  def spec: Spec[Any, AocError] = suite("Day15")(
    test("parse accepts comma-separated starting numbers") {
      val parsed = parse("test", "0,3,6")
      val values = parsed.toOption.map(input => input.startingNumbers.map(spokenNumberValue))
      assertTrue(values == Some(Seq(0, 3, 6)))
    },
    test("parse ignores surrounding whitespace and a trailing newline") {
      val parsed = parse("test", " 0, 3, 6 \n")
      val values = parsed.toOption.map(input => input.startingNumbers.map(spokenNumberValue))
      assertTrue(values == Some(Seq(0, 3, 6)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects a non-numeric token")(assertTrue(parse("test", "0,three,6").isLeft)),
    test("parse rejects an empty token")(assertTrue(parse("test", "0,,6").isLeft)),
    test("parse rejects a negative number")(assertTrue(parse("test", "0,-3,6").isLeft)),
    test("part1 matches all official examples") {
      assertTrue(part1Examples.forall { (text, expected) =>
        parse("test", text).toOption.exists(input => spokenNumberValue(part1(input)) == expected)
      })
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day15.txt")
        result = part1(input)
      yield assertTrue(spokenNumberValue(result) == 232)
    },
    test("part2 matches the 0,3,6 example") {
      val parsed = parse("test", "0,3,6")
      assertTrue(parsed.toOption.exists(input => spokenNumberValue(part2(input)) == 175594))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day15.txt")
        result = part2(input)
      yield assertTrue(spokenNumberValue(result) == 18929178)
    },
  )
  end spec

end Day15Test
