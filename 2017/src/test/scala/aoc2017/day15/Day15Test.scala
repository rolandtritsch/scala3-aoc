package aoc2017.day15

import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val exampleInput: String = """Generator A starts with 65
                                       |Generator B starts with 8921""".stripMargin

  def spec: Spec[Any, Any] = suite("Day15")(
    test("parse example input"):
      val input = parse("test", exampleInput).toOption.get
      assertTrue(input.generatorA == 65L, input.generatorB == 8921L)
    ,
    test("part1 example"):
      val input = parse("test", exampleInput).toOption.get
      assertTrue(part1(input) == 588)
    ,
    test("part1 real input"):
      for input <- readFile("inputs/Day15.txt") yield assertTrue(part1(input) == 594)
    ,
    test("part2 example"):
      val input = parse("test", exampleInput).toOption.get
      assertTrue(part2(input) == 309)
    ,
    test("part2 real input"):
      for input <- readFile("inputs/Day15.txt") yield assertTrue(part2(input) == 328),
  )
  end spec

end Day15Test
