package aoc2024.day03

import aoc2024.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example1 = "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))"
  private val example2 = "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))"

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - official part one example"):
      assertTrue(
        parse("sample", example1) == Right(Memory(Seq(
          Instruction.Mul(2, 4),
          Instruction.Mul(5, 5),
          Instruction.Mul(11, 8),
          Instruction.Mul(8, 5),
        )))
      )
    ,
    test("parse - official part two example keeps switches"):
      assertTrue(
        parse("sample", example2) == Right(Memory(Seq(
          Instruction.Mul(2, 4),
          Instruction.Disable,
          Instruction.Mul(5, 5),
          Instruction.Mul(11, 8),
          Instruction.Enable,
          Instruction.Mul(8, 5),
        )))
      )
    ,
    test("parse - rejects non 1-3 digit operands and malformed mul"):
      assertTrue(
        parse("sample", "mul(4*, mul(6,9!, ?(12,34), or mul ( 2 , 4 )") == Right(Memory(Seq.empty))
      )
    ,
    test("parse - rejects operands over three digits"):
      assertTrue(
        parse("sample", "mul(1234,5)mul(1,2345)mul(12,345)") ==
          Right(Memory(Seq(Instruction.Mul(12, 345))))
      )
    ,
    test("parse - finds a mul nested after a malformed mul"):
      assertTrue(parse("sample", "mul(mul(1,2))") == Right(Memory(Seq(Instruction.Mul(1, 2)))))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected corrupted program memory"))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example1).map(part1) == Right(161))
    ,
    test("readFile - real input"):
      readFile("inputs/Day03.txt").map(memory => assertTrue(memory.instructions.nonEmpty))
    ,
    test("part1 - real input"):
      readFile("inputs/Day03.txt").map(memory => assertTrue(part1(memory) == 187833789))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example2).map(part2) == Right(48))
    ,
    test("part2 - real input"):
      readFile("inputs/Day03.txt").map(memory => assertTrue(part2(memory) == 94455185)),
  )
  end spec

end Day03Test
