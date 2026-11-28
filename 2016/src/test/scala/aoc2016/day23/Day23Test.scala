package aoc2016.day23

import aoc2016.util.AocError
import zio.test.*

object Day23Test extends ZIOSpecDefault:

  import Instruction.*
  import Register.*
  import Value.*

  private val officialExample = """cpy 2 a
                                  |tgl a
                                  |tgl a
                                  |tgl a
                                  |cpy 1 a
                                  |dec a
                                  |dec a""".stripMargin

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse - maps the official example to typed instructions"):
      assertTrue(
        parse("sample", officialExample) == Right(Seq(
          Copy(Literal(2), A),
          Toggle(RegisterValue(A)),
          Toggle(RegisterValue(A)),
          Toggle(RegisterValue(A)),
          Copy(Literal(1), A),
          Decrement(A),
          Decrement(A),
        ))
      )
    ,
    test("parse - reads a register jump offset and a literal target"):
      assertTrue(
        parse("sample", "jnz 1 c\ncpy -16 c\ntgl 3") == Right(
          Seq(JumpNotZero(Literal(1), RegisterValue(C)), Copy(Literal(-16), C), Toggle(Literal(3)))
        )
      )
    ,
    test("parse - rejects malformed instructions and operands"):
      assertTrue(
        Seq(
          "nop a",
          "cpy 1 2",
          "inc 1",
          "dec a b",
          "jnz nope 1",
          "tgl nope",
          "cpy 999999999999999999 a",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - reports the malformed instruction line"):
      assertTrue(parse("sample", "inc a\nnop a").left.exists {
        case AocError.ParseError("sample", message) => message.contains("line 2")
        case _                                      => false
      })
    ,
    test("toggle - flips one- and two-argument instructions"):
      val toggled = Seq(
        Copy(Literal(1), A),
        Increment(B),
        Decrement(C),
        JumpNotZero(RegisterValue(A), Literal(2)),
        Toggle(RegisterValue(D)),
      ).map(toggle)
      assertTrue(
        toggled == Seq(
          JumpNotZero(Literal(1), RegisterValue(A)),
          Decrement(B),
          Increment(C),
          Invalid,
          Increment(D),
        )
      )
    ,
    test("part1 - official example ends with a = 3"):
      assertTrue(parse("sample", officialExample).map(part1) == Right(3))
    ,
    test("part1 - toggle outside the program is a no-op"):
      val instructions = Seq(Copy(Literal(-1), A), Toggle(Literal(5)))
      assertTrue(part1(instructions) == -1)
    ,
    test("readFile and part1 - personal input"):
      readFile("inputs/Day23.txt")
        .map(input => assertTrue(input.size == 26 && part1(input) == 12560))
    ,
    test("part2 - official example ends with a = 3"):
      assertTrue(parse("sample", officialExample).map(part2) == Right(3))
    ,
    test("part2 - collapsing a countdown loop matches a faithful step run"):
      val countdown = Seq(
        Copy(Literal(5), C),
        Increment(A),
        Decrement(C),
        JumpNotZero(RegisterValue(C), Literal(-2)),
      )
      val collapsed = part2(countdown)
      val faithful = execute(countdown, Registers(a = 12, b = 0, c = 0, d = 0)).a
      assertTrue(collapsed == faithful && collapsed == 17)
    ,
    test("readFile and part2 - personal input"):
      readFile("inputs/Day23.txt").map(input => assertTrue(part2(input) == 479009120)),
  )

  end spec

end Day23Test
