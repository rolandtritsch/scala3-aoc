package aoc2017.day23

import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val part1Answer = 6724L

  private val part2Answer = 903L

  private val noJumpExample = """set a 5
                                |sub a 5
                                |jnz a 2
                                |mul a 7
                                |mul a 11""".stripMargin

  private val skipMulExample = """set a 1
                                 |jnz a 2
                                 |mul a 7
                                 |mul a 11""".stripMargin

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects malformed instruction"):
      assertTrue(parse("sample", "frobnicate a 1 2").isLeft)
    ,
    test("parse - rejects a non-register target"):
      assertTrue(parse("sample", "set 5 1").isLeft)
    ,
    test("part1 - counts every mul when jnz is not taken"):
      val input = parse("noJumpExample", noJumpExample).toOption.get
      assertTrue(part1(input) == 2L)
    ,
    test("part1 - jnz skips the next mul"):
      val input = parse("skipMulExample", skipMulExample).toOption.get
      assertTrue(part1(input) == 1L)
    ,
    test("part1 - real input"):
      readFile("inputs/Day23.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - real input"):
      readFile("inputs/Day23.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day23Test
