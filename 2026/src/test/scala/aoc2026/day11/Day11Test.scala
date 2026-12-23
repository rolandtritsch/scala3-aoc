package aoc2026.day11

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example = """acc = acc + 48 if acc < 460
                          |acc = 1538 - acc
                          |acc = 2109 - acc if acc > 1055
                          |acc = acc + 513
                          |acc = acc + -8 if acc > 1554
                          |acc = 3937 - acc
                          |acc = 4773 - acc if acc > 2385
                          |acc = acc + 1 if acc > 2380
                          |acc = 4765 - acc if acc < 2382
                          |acc = acc + -1 if acc < 2384
                          |acc = 4769 - acc if acc < 2385
                          |acc = acc + -359""".stripMargin

  private val exampleSoftware = Software(Seq(
    Instruction.Add(48, Some(Condition.LessThan(460))),
    Instruction.SubtractFrom(1538, None),
    Instruction.SubtractFrom(2109, Some(Condition.GreaterThan(1055))),
    Instruction.Add(513, None),
    Instruction.Add(-8, Some(Condition.GreaterThan(1554))),
    Instruction.SubtractFrom(3937, None),
    Instruction.SubtractFrom(4773, Some(Condition.GreaterThan(2385))),
    Instruction.Add(1, Some(Condition.GreaterThan(2380))),
    Instruction.SubtractFrom(4765, Some(Condition.LessThan(2382))),
    Instruction.Add(-1, Some(Condition.LessThan(2384))),
    Instruction.SubtractFrom(4769, Some(Condition.LessThan(2385))),
    Instruction.Add(-359, None),
  ))

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleSoftware))
    ,
    test("parse - blank lines are ignored"):
      assertTrue(
        parse("sample", "  \n\nacc = acc + 1\n\t\n") ==
          Right(Software(Seq(Instruction.Add(1, None))))
      )
    ,
    test("parse - unconditional subtract"):
      assertTrue(
        parse("sample", "acc = 5 - acc") == Right(Software(Seq(Instruction.SubtractFrom(5, None))))
      )
    ,
    test("parse - negative and positive literals"):
      assertTrue(
        parse("sample", "acc = acc + -3\nacc = +4 - acc") ==
          Right(Software(Seq(Instruction.Add(-3, None), Instruction.SubtractFrom(4, None))))
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one instruction"))
      )
    ,
    test("parse - unexpected instruction"):
      assertTrue(
        parse("sample", "acc = acc * 2") ==
          Left(AocError.ParseError("sample", "line 1: unexpected instruction 'acc = acc * 2'"))
      )
    ,
    test("parse - unexpected condition"):
      assertTrue(
        parse("sample", "acc = acc + 1 if acc = 2") == Left(
          AocError
            .ParseError("sample", "line 1: unexpected condition in 'acc = acc + 1 if acc = 2'")
        )
      )
    ,
    test("parse - invalid number"):
      assertTrue(
        parse("sample", "acc = acc + x") ==
          Left(AocError.ParseError("sample", "line 1: invalid number 'x'"))
      )
    ,
    test("parse - line number counts blank lines"):
      assertTrue(
        parse("sample", "acc = acc + 1\n\nacc = acc * 2") ==
          Left(AocError.ParseError("sample", "line 3: unexpected instruction 'acc = acc * 2'"))
      )
    ,
    test("holds - both comparisons"):
      assertTrue(
        holds(Condition.LessThan(10), 9),
        !holds(Condition.LessThan(10), 10),
        holds(Condition.GreaterThan(10), 11),
        !holds(Condition.GreaterThan(10), 10),
      )
    ,
    test("execute - guard blocks the instruction"):
      assertTrue(
        execute(Instruction.Add(10, Some(Condition.LessThan(100))), 90) == 100,
        execute(Instruction.Add(10, Some(Condition.LessThan(100))), 100) == 100,
        execute(Instruction.SubtractFrom(93, Some(Condition.GreaterThan(100))), 11) == 11,
      )
    ,
    test("executeSoftware - official example produces 3545"):
      assertTrue(
        parse("sample", example).map(software => executeSoftware(software, 2026)) == Right(3545)
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(3545))
    ,
    test("readFile - real input"):
      readFile("inputs/Day11.txt").map(software => assertTrue(software.instructions.length == 178))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day11-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day11-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day11.txt").map(software => assertTrue(part1(software) == 20000939L))
    ,
    test("part2 - official example counts 40 location IDs"):
      assertTrue(parse("sample", example).map(part2) == Right(40L))
    ,
    test("part2 - unconditional instructions have one preimage"):
      assertTrue(
        part2(Software(Seq(Instruction.Add(5, None)))) == 1L,
        part2(Software(Seq(Instruction.SubtractFrom(10, None)))) == 1L,
      )
    ,
    test("part2 - condition splits changed and unchanged preimages"):
      assertTrue(
        part2(Software(Seq(Instruction.Add(1, Some(Condition.LessThan(2026)))))) == 2L,
        part2(Software(Seq(Instruction.SubtractFrom(10, Some(Condition.LessThan(0)))))) == 2L,
        part2(Software(Seq(Instruction.Add(1, Some(Condition.GreaterThan(2026)))))) == 1L,
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day11.txt").map(software => assertTrue(part2(software) == 181611556387898L)),
  )
  end spec

end Day11Test
