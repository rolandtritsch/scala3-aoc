package aoc2022.day10

import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val smallExample = """noop
                               |addx 3
                               |addx -5""".stripMargin

  private val example = """addx 15
                          |addx -11
                          |addx 6
                          |addx -3
                          |addx 5
                          |addx -1
                          |addx -8
                          |addx 13
                          |addx 4
                          |noop
                          |addx -1
                          |addx 5
                          |addx -1
                          |addx 5
                          |addx -1
                          |addx 5
                          |addx -1
                          |addx 5
                          |addx -1
                          |addx -35
                          |addx 1
                          |addx 24
                          |addx -19
                          |addx 1
                          |addx 16
                          |addx -11
                          |noop
                          |noop
                          |addx 21
                          |addx -15
                          |noop
                          |noop
                          |addx -3
                          |addx 9
                          |addx 1
                          |addx -3
                          |addx 8
                          |addx 1
                          |addx 5
                          |noop
                          |noop
                          |noop
                          |noop
                          |noop
                          |addx -36
                          |noop
                          |addx 1
                          |addx 7
                          |noop
                          |noop
                          |noop
                          |addx 2
                          |addx 6
                          |noop
                          |noop
                          |noop
                          |noop
                          |noop
                          |addx 1
                          |noop
                          |noop
                          |addx 7
                          |addx 1
                          |noop
                          |addx -13
                          |addx 13
                          |addx 7
                          |noop
                          |addx 1
                          |addx -33
                          |noop
                          |noop
                          |noop
                          |addx 2
                          |noop
                          |noop
                          |noop
                          |addx 8
                          |noop
                          |addx -1
                          |addx 2
                          |addx 1
                          |noop
                          |addx 17
                          |addx -9
                          |addx 1
                          |addx 1
                          |addx -3
                          |addx 11
                          |noop
                          |noop
                          |addx 1
                          |noop
                          |addx 1
                          |noop
                          |noop
                          |addx -13
                          |addx -19
                          |addx 1
                          |addx 3
                          |addx 26
                          |addx -30
                          |addx 12
                          |addx -1
                          |addx 3
                          |addx 1
                          |noop
                          |noop
                          |noop
                          |addx -9
                          |addx 18
                          |addx 1
                          |addx 2
                          |noop
                          |noop
                          |addx 9
                          |noop
                          |noop
                          |noop
                          |addx -1
                          |addx 2
                          |addx -37
                          |addx 1
                          |addx 3
                          |noop
                          |addx 15
                          |addx -21
                          |addx 22
                          |addx -6
                          |addx 1
                          |noop
                          |addx 2
                          |addx 1
                          |noop
                          |addx -10
                          |noop
                          |noop
                          |addx 20
                          |addx 1
                          |addx 2
                          |addx 2
                          |addx -6
                          |addx -11
                          |noop
                          |noop
                          |noop""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse reads instructions from the example"):
      assertTrue(parsed(smallExample).exists(
        _.instructions == Seq(Instruction.Noop, Instruction.Addx(3), Instruction.Addx(-5))
      ))
    ,
    test("parse accepts surrounding whitespace, blank lines, and a trailing newline"):
      assertTrue(parse("test", "  noop \n\n addx   -5 \n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty whitespace-only input")(assertTrue(parse("test", " \n ").isLeft)),
    test("parse rejects an unknown opcode")(assertTrue(parse("test", "jmp 3").isLeft)),
    test("parse rejects an addx without a value")(assertTrue(parse("test", "addx").isLeft)),
    test("parse rejects an addx with extra tokens")(assertTrue(parse("test", "addx 1 2").isLeft)),
    test("parse rejects a non-numeric addx value")(assertTrue(parse("test", "addx x").isLeft)),
    test("parse rejects a noop with extra tokens")(assertTrue(parse("test", "noop 1").isLeft)),
    test("cycleXValues holds X through an addx until it completes"):
      assertTrue(
        parsed(smallExample).exists(input => cycleXValues(input.instructions) == Seq(1, 1, 1, 4, 4))
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(13140))
    ,
    test("renderCrt matches the official example image"):
      val expected = Seq(
        "##..##..##..##..##..##..##..##..##..##..",
        "###...###...###...###...###...###...###.",
        "####....####....####....####....####....",
        "#####.....#####.....#####.....#####.....",
        "######......######......######......####",
        "#######.......#######.......#######.....",
      )
      assertTrue(parsed(example).map(renderCrt) == Some(expected))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day10.txt")
        result = part1(input)
      yield assertTrue(result == 13680)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day10.txt")
        result = part2(input)
      yield assertTrue(result == Right("PZGPKPEB")),
  )
  end spec

end Day10Test
