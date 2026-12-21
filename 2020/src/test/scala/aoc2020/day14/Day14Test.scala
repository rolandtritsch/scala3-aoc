package aoc2020.day14

import aoc2020.util.AocError
import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val example: String =
    Seq("mask = XXXXXXXXXXXXXXXXXXXXXXXXXXXXX1XXXX0X", "mem[8] = 11", "mem[7] = 101", "mem[8] = 0")
      .mkString("\n")

  private val example2: String = Seq(
    "mask = 000000000000000000000000000000X1001X",
    "mem[42] = 100",
    "mask = 00000000000000000000000000000000X0XX",
    "mem[26] = 1",
  ).mkString("\n")

  private def maskBit(symbol: Char): MaskBit = symbol match
    case '0' => MaskBit.Zero
    case '1' => MaskBit.One
    case _   => MaskBit.Floating

  private def maskOf(text: String): Mask = Mask(text.toSeq.map(maskBit))

  def spec: Spec[Any, AocError] = suite("Day14")(
    test("parse reads the official example") {
      val expected = Input(Seq(
        Instruction.SetMask(maskOf("XXXXXXXXXXXXXXXXXXXXXXXXXXXXX1XXXX0X")),
        Instruction.Write(8L, 11L),
        Instruction.Write(7L, 101L),
        Instruction.Write(8L, 0L),
      ))
      assertTrue(parse("test", example) == Right(expected))
    },
    test("parse ignores surrounding blank lines and line whitespace") {
      val padded = s"\n\n  ${example.replace("\n", "\n  ")}  \n\n"
      assertTrue(parse("test", padded).toOption.exists(_.instructions.length == 4))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n\n").isLeft)),
    test("parse rejects a line without '='")(assertTrue(parse("test", "mask").isLeft)),
    test("parse rejects an unknown directive")(assertTrue(parse("test", "data[1] = 2").isLeft)),
    test("parse rejects a mask of the wrong width")(assertTrue(
      parse("test", "mask = XXXX").isLeft
    )),
    test("parse rejects an invalid mask character") {
      val invalid = "mask = " + ("X" * 35) + "2"
      assertTrue(parse("test", invalid).isLeft)
    },
    test("parse rejects malformed memory writes") {
      assertTrue(
        parse("test", "mem[8 = 11").isLeft,
        parse("test", "mem[] = 11").isLeft,
        parse("test", "mem[-1] = 11").isLeft,
        parse("test", "mem[8] = ab").isLeft,
      )
    },
    test("parse rejects numbers wider than 36 bits") {
      assertTrue(
        parse("test", "mem[68719476736] = 1").isLeft,
        parse("test", "mem[1] = 68719476736").isLeft,
      )
    },
    test("parse accepts the largest 36-bit address and value") {
      assertTrue(
        parse("test", "mem[68719476735] = 68719476735") ==
          Right(Input(Seq(Instruction.Write(68719476735L, 68719476735L))))
      )
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 165L))
    },
    test("part1 leaves a value unchanged before any mask is set") {
      val parsed = parse("test", "mem[3] = 7")
      assertTrue(parsed.toOption.exists(input => part1(input) == 7L))
    },
    test("part1 overwrites earlier value at the same address") {
      val parsed = parse("test", "mem[3] = 7\nmem[3] = 9")
      assertTrue(parsed.toOption.exists(input => part1(input) == 9L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day14.txt")
        result = part1(input)
      yield assertTrue(result == 7440382076205L)
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example2)
      assertTrue(parsed.toOption.exists(input => part2(input) == 208L))
    },
    test("part2 leaves an address unchanged before any mask is set") {
      val parsed = parse("test", "mem[3] = 7")
      assertTrue(parsed.toOption.exists(input => part2(input) == 7L))
    },
    test("part2 writes one address when the mask has no floating bits") {
      val parsed = parse("test", s"mask = ${"0" * 36}\nmem[3] = 7")
      assertTrue(parsed.toOption.exists(input => part2(input) == 7L))
    },
    test("part2 overwrites earlier value at a decoded address") {
      val parsed = parse("test", s"mask = ${"0" * 36}\nmem[3] = 7\nmem[3] = 9")
      assertTrue(parsed.toOption.exists(input => part2(input) == 9L))
    },
    test("part2 expands every floating bit into both values") {
      val mask = ("0" * 34) + "XX"
      val parsed = parse("test", s"mask = $mask\nmem[0] = 1")
      assertTrue(parsed.toOption.exists(input => part2(input) == 4L))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day14.txt")
        result = part2(input)
      yield assertTrue(result == 4200656704538L)
    },
  )
  end spec

end Day14Test
