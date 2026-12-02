package aoc2017.day24

import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val part1Answer = 1695

  private val part2Answer = 1673

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects a component with a single port"):
      assertTrue(parse("sample", "3").isLeft)
    ,
    test("parse - rejects a non-numeric port"):
      assertTrue(parse("sample", "a/b").isLeft)
    ,
    test("parse - rejects a negative port"):
      assertTrue(parse("sample", "-1/2").isLeft)
    ,
    test("part1 - example reaches strength 31"):
      readFile("inputs/Day24Example.txt").map(input => assertTrue(part1(input) == 31))
    ,
    test("part1 - real input"):
      readFile("inputs/Day24.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example reaches length 4 and strength 19"):
      readFile("inputs/Day24Example.txt").map(input => assertTrue(part2(input) == 19))
    ,
    test("part2 - real input"):
      readFile("inputs/Day24.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day24Test
