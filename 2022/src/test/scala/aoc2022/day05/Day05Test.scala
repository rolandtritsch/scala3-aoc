package aoc2022.day05

import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = """    [D]
                          |[N] [C]
                          |[Z] [M] [P]
                          | 1   2   3
                          |
                          |move 1 from 2 to 1
                          |move 3 from 1 to 3
                          |move 2 from 2 to 1
                          |move 1 from 1 to 2
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse accepts the official example"):
      assertTrue(parse("test", example).exists(_.stacks.length == 3))
    ,
    test("parse rejects input without a blank separator"):
      assertTrue(parse("test", "[A]\n 1\nmove 1 from 1 to 1").isLeft)
    ,
    test("parse rejects a move referencing an unknown stack"):
      assertTrue(parse("test", "[A]\n 1\n\nmove 1 from 1 to 2").isLeft)
    ,
    test("parse rejects a malformed move"):
      assertTrue(parse("test", "[A]\n 1\n\nmove one from 1 to 1").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.flatMap(part1).contains("CMZ"))
    ,
    test("part1 returns None when a move exceeds a stack"):
      assertTrue(parse("test", "[A]\n 1\n\nmove 2 from 1 to 1").toOption.flatMap(part1).isEmpty)
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.flatMap(part2).contains("MCD"))
    ,
    test("part2 returns None when a move exceeds a stack"):
      assertTrue(parse("test", "[A]\n 1\n\nmove 2 from 1 to 1").toOption.flatMap(part2).isEmpty)
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day05.txt")
        result = part1(input)
      yield assertTrue(result.contains("ZRLJGSCTR"))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day05.txt")
        result = part2(input)
      yield assertTrue(result.contains("PRTTGRFPB")),
  )
  end spec

end Day05Test
