package aoc2021.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example = """Player 1 starting position: 4
                          |Player 2 starting position: 8""".stripMargin

  def spec: Spec[Any, Any] = suite("Day21")(
    test("parse accepts the official example"):
      val parsed = parse("test", example).toOption
        .map(input => (positionValue(input.player1), positionValue(input.player2)))
      assertTrue(parsed == Some((4, 8)))
    ,
    test("parse accepts a trailing newline and surrounding spaces"):
      assertTrue(parse("test", s"  $example\n").isRight)
    ,
    test("parse rejects an out-of-range position"):
      assertTrue(parse("test", example.replace(": 8", ": 11")).isLeft)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).map(part1) == Right(739785L))
    ,
    test("part2 matches the official example win counts"):
      val counts = parse("test", example).map(diracWinCounts)
      assertTrue(counts == Right((444356092776315L, 341960390180808L)))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).map(part2) == Right(444356092776315L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day21.txt")
        result = part1(input)
      yield assertTrue(result == 908091L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day21.txt")
        result = part2(input)
      yield assertTrue(result == 190897246590017L),
  )
  end spec

end Day21Test
