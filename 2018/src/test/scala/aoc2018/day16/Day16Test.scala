package aoc2018.day16

import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val example = """Before: [3, 2, 1, 1]
                          |9 2 1 2
                          |After:  [3, 2, 2, 1]""".stripMargin

  private val sampleAndProgram = """Before: [3, 2, 1, 1]
                                   |9 2 1 2
                                   |After:  [3, 2, 2, 1]
                                   |
                                   |9 2 1 2
                                   |5 0 1 0""".stripMargin

  private val exampleSample = aoc2018.day16
    .Sample(Registers(Vector(3, 2, 1, 1)), Instruction(9, 2, 1, 2), Registers(Vector(3, 2, 2, 1)))

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse - official example sample"):
      assertTrue(parse("sample", example).map(_.samples) == Right(Seq(exampleSample)))
    ,
    test("parse - captures the test program"):
      val expected =
        Input(Seq(exampleSample), Seq(Instruction(9, 2, 1, 2), Instruction(5, 0, 1, 0)))
      assertTrue(parse("sample", sampleAndProgram) == Right(expected))
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        Seq(
          "Before: [3, 2, 1]",
          "Before: [3, 2, 1, x]\n9 2 1 2\nAfter:  [3, 2, 2, 1]",
          "Before: [3, 2, 1, 1]\n9 2 1\nAfter:  [3, 2, 2, 1]",
          "Before: [3, 2, 1, 1]\n9 2 1 2\nAfter:  [3, 2, 1]",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(1))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day16.txt").map(input => assertTrue(part1(input) == 642))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day16.txt").map(input => assertTrue(part2(input) == 481)),
  )
  end spec

end Day16Test
