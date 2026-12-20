package aoc2020.day08

import aoc2020.util.AocError
import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example: String =
    Seq("nop +0", "acc +1", "jmp +4", "acc +3", "jmp -3", "acc -99", "acc +1", "jmp -4", "acc +6")
      .mkString("\n")

  def spec: Spec[Any, AocError] = suite("Day08")(
    test("parse reads operations and signed arguments") {
      val parsed = parse("test", example)
      val instructions = parsed.toOption.map(_.instructions.take(4).toSeq)
      val expected = Seq(
        Instruction(Operation.Nop, 0),
        Instruction(Operation.Acc, 1),
        Instruction(Operation.Jmp, 4),
        Instruction(Operation.Acc, 3),
      )
      assertTrue(instructions == Some(expected))
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", "  acc +1  \n\tjmp -2\n")
      assertTrue(parsed.toOption.exists(_.instructions.length == 2))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "acc +1\n\nnop +0").isLeft)),
    test("parse rejects an unknown operation")(assertTrue(parse("test", "add +1").isLeft)),
    test("parse rejects a missing argument")(assertTrue(parse("test", "acc").isLeft)),
    test("parse rejects extra fields")(assertTrue(parse("test", "acc +1 +2").isLeft)),
    test("parse rejects an unsigned argument")(assertTrue(parse("test", "acc 1").isLeft)),
    test("parse rejects a non-numeric argument")(assertTrue(parse("test", "acc +x").isLeft)),
    test("parse rejects an out-of-range argument") {
      assertTrue(parse("test", "jmp +99999999999999999999").isLeft)
    },
    test("part1 matches the official example") {
      val result = parse("test", example).toOption.map(part1)
      assertTrue(result == Some(5))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day08.txt")
        result = part1(input)
      yield assertTrue(result == 1563)
    },
    test("part2 matches the official example") {
      val result = parse("test", example).toOption.flatMap(part2)
      assertTrue(result == Some(8))
    },
    test("part2 returns None when the only repair still loops") {
      val result = parse("test", "nop +0").toOption.flatMap(part2)
      assertTrue(result.isEmpty)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day08.txt")
        result = part2(input)
      yield assertTrue(result == Some(767))
    },
  )
  end spec

end Day08Test
