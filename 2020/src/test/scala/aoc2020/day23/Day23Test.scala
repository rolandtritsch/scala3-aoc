package aoc2020.day23

import aoc2020.util.AocError
import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example: String = "389125467"

  def spec: Spec[Any, AocError] = suite("Day23")(
    test("parse reads the official example labels") {
      val parsed = parse("test", example)
      val labels = parsed.toOption.map(input => input.cups.map(cupLabel))
      assertTrue(labels == Some(Seq(3, 8, 9, 1, 2, 5, 4, 6, 7)))
    },
    test("parse ignores surrounding whitespace and newlines") {
      val parsed = parse("test", s"\n  $example  \n")
      assertTrue(parsed.toOption.exists(input => input.cups.length == 9))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects a non-digit label")(assertTrue(parse("test", "123a5").isLeft)),
    test("parse rejects a zero label")(assertTrue(parse("test", "01234").isLeft)),
    test("parse rejects duplicate labels")(assertTrue(parse("test", "11234").isLeft)),
    test("parse rejects non-contiguous labels")(assertTrue(parse("test", "1253").isLeft)),
    test("parse rejects fewer than four cups")(assertTrue(parse("test", "123").isLeft)),
    test("part1 matches the official example after 100 moves") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 67384529L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day23.txt")
        result = part1(input)
      yield assertTrue(result == 39564287L)
    },
    test("part2 matches the official example after ten million moves") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 149245887792L))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day23.txt")
        result = part2(input)
      yield assertTrue(result == 404431096944L)
    },
  )
  end spec

end Day23Test
