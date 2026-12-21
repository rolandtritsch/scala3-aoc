package aoc2021.day10

import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val example = """[({(<(())[]>[[{[]{<()<>>
                          |[(()[<>])]({[<{<<[]>>(
                          |{([(<{}[<>[]}>{[]{[(<()>
                          |(((({<>}<{<{<>}{[]{[]{}
                          |[[<[([]))<([[{}[[()]]]
                          |[{[{({}]{}}([{[{{{}}([]
                          |{<[[]]>}<{[{[{[]{()[[[]
                          |[<(<(<(<{}))><([]([]()
                          |<{([([[(<>()){}]>(<<{{
                          |<{([{{}}[<[[[<>{}]]]>[]]""".stripMargin

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse reads the official example lines"):
      val parsed = parse("test", example).toOption.map(_.lines)
      assertTrue(
        parsed.map(_.map(_.symbols.length)) == Some(Seq(24, 22, 24, 23, 22, 23, 23, 22, 22, 24))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty line"):
      assertTrue(parse("test", "()\n\n()").isLeft)
    ,
    test("parse rejects an invalid navigation character"):
      assertTrue(parse("test", "(x)").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 26397))
    ,
    test("part2 matches the official example"):
      assertTrue(
        parse("test", example).toOption.exists(input => part2(input) == Right(BigInt(288957)))
      )
    ,
    test("part2 rejects input with no incomplete lines"):
      assertTrue(parse("test", "(]").toOption.exists(input => part2(input).isLeft))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day10.txt")
        result = part1(input)
      yield assertTrue(result == 311949)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day10.txt")
        result = part2(input)
      yield assertTrue(result == Right(BigInt(3042730309L))),
  )
  end spec

end Day10Test
