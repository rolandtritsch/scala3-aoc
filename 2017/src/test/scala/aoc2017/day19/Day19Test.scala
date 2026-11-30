package aoc2017.day19

import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val part1Answer = "PVBSCMEQHY"

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects an unrecognized character"):
      assertTrue(parse("sample", "|@").isLeft)
    ,
    test("parse - rejects a diagram without an entry point"):
      assertTrue(parse("sample", "   ").isLeft)
    ,
    test("part1 - example collects ABCDEF"):
      readFile("inputs/Day19Example.txt").map(input => assertTrue(part1(input) == "ABCDEF"))
    ,
    test("part1 - real input"):
      readFile("inputs/Day19.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day19Test
