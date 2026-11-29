package aoc2017.day03

import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val part1Answer = 371

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects non-integer characters"):
      assertTrue(parse("sample", "abc").isLeft)
    ,
    test("parse - accepts valid integer"):
      assertTrue(parse("sample", "368078") == Right(Input(368078)))
    ,
    test("part1 - example 1"):
      assertTrue(part1(Input(1)) == 0)
    ,
    test("part1 - example 12"):
      assertTrue(part1(Input(12)) == 3)
    ,
    test("part1 - example 23"):
      assertTrue(part1(Input(23)) == 2)
    ,
    test("part1 - example 1024"):
      assertTrue(part1(Input(1024)) == 31)
    ,
    test("readFile - test"):
      readFile("inputs/Day03Test.txt")
        .map(obtained => assertTrue(parse("sample", "12") == Right(obtained)))
    ,
    test("part1 - test input"):
      readFile("inputs/Day03Test.txt").map(input => assertTrue(part1(input) == 3))
    ,
    test("part1 - real input"):
      readFile("inputs/Day03.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day03Test
