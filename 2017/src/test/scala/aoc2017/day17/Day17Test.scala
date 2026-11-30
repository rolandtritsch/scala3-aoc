package aoc2017.day17

import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val part1Answer = 1311
  private val part2Answer = 39170601

  def spec: Spec[Any, Any] = suite("Day17")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects non-integer characters"):
      assertTrue(parse("sample", "abc").isLeft)
    ,
    test("parse - rejects negative integer"):
      assertTrue(parse("sample", "-1").isLeft)
    ,
    test("parse - accepts valid integer"):
      assertTrue(parse("sample", "3") == Right(Input(3)))
    ,
    test("part1 - example step count 3"):
      assertTrue(part1(Input(3)) == 638)
    ,
    test("readFile - test"):
      readFile("inputs/Day17Test.txt")
        .map(obtained => assertTrue(parse("sample", "3") == Right(obtained)))
    ,
    test("part1 - test input"):
      readFile("inputs/Day17Test.txt").map(input => assertTrue(part1(input) == 638))
    ,
    test("part1 - real input"):
      readFile("inputs/Day17.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - real input"):
      readFile("inputs/Day17.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day17Test
