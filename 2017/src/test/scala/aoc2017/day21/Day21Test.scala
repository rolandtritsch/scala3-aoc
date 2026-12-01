package aoc2017.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day21")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects a rule without an arrow"):
      assertTrue(parse("sample", "../.# ##./#../...").isLeft)
    ,
    test("parse - rejects a ragged pattern"):
      assertTrue(parse("sample", "../.# => ##./#../.").isLeft)
    ,
    test("parse - rejects an output of the wrong size"):
      assertTrue(parse("sample", "../.# => ##./#.").isLeft)
    ,
    test("part1 - example reaches 12 on-pixels after two iterations"):
      readFile("inputs/Day21Example.txt")
        .map(book => assertTrue(onCountAfter(book, startGrid, 2) == 12))
    ,
    test("part1 - real input"):
      readFile("inputs/Day21.txt").map(book => assertTrue(part1(book) == part1Answer))
    ,
    test("part2 - real input"):
      readFile("inputs/Day21.txt").map(book => assertTrue(part2(book) == part2Answer)),
  )
  end spec

  private val part1Answer: Int = 205

  private val part2Answer: Int = 3389823

end Day21Test
