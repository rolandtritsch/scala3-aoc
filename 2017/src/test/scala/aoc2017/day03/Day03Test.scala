package aoc2017.day03

import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val part1Answer = 371
  private val part2Answer = 369601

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
      readFile("inputs/Day03.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example target 1"):
      assertTrue(part2(Input(1)) == 2)
    ,
    test("part2 - example target 2"):
      assertTrue(part2(Input(2)) == 4)
    ,
    test("part2 - example target 4"):
      assertTrue(part2(Input(4)) == 5)
    ,
    test("part2 - example target 5"):
      assertTrue(part2(Input(5)) == 10)
    ,
    test("part2 - example target 10"):
      assertTrue(part2(Input(10)) == 11)
    ,
    test("part2 - example target 11"):
      assertTrue(part2(Input(11)) == 23)
    ,
    test("part2 - example target 23"):
      assertTrue(part2(Input(23)) == 25)
    ,
    test("part2 - example target 25"):
      assertTrue(part2(Input(25)) == 26)
    ,
    test("part2 - real input"):
      readFile("inputs/Day03.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day03Test
