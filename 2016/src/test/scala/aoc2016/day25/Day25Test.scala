package aoc2016.day25

import aoc2016.util.AocError
import zio.test.*

object Day25Test extends ZIOSpecDefault:

  import Instruction.*
  import Register.*
  import Value.*

  private val transmitting = """cpy 0 a
                               |out a
                               |cpy 1 a
                               |out a
                               |cpy 2 a
                               |out a""".stripMargin

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse - maps a transmitting program to typed instructions"):
      assertTrue(
        parse("sample", transmitting) == Right(Seq(
          Copy(Literal(0), A),
          Out(RegisterValue(A)),
          Copy(Literal(1), A),
          Out(RegisterValue(A)),
          Copy(Literal(2), A),
          Out(RegisterValue(A)),
        ))
      )
    ,
    test("parse - reads a literal out value and a register jump offset"):
      assertTrue(
        parse("sample", "out 1\njnz 1 c\nout b") == Right(
          Seq(Out(Literal(1)), JumpNotZero(Literal(1), RegisterValue(C)), Out(RegisterValue(B)))
        )
      )
    ,
    test("parse - rejects malformed instructions and operands"):
      assertTrue(
        Seq("nop a", "cpy 1 2", "inc 1", "out", "jnz nope 1", "out 999999999999999999")
          .forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - reports the malformed instruction line"):
      assertTrue(parse("sample", "out 0\nnop a").left.exists {
        case AocError.ParseError("sample", message) => message.contains("line 2")
        case _                                      => false
      })
    ,
    test("execute - transmits each out value in order and halts"):
      val instructions = parse("sample", transmitting).toOption.get
      assertTrue(execute(instructions) == Seq(0, 1, 2))
    ,
    test("part1 - a program that emits 0,1 forever accepts seed 1"):
      val clock = Seq(Out(Literal(0)), Out(Literal(1)), JumpNotZero(Literal(1), Literal(-2)))
      assertTrue(part1(clock) == 1)
    ,
    test("readFile and part1 - personal input"):
      readFile("inputs/Day25.txt").map(input => assertTrue(input.size == 30 && part1(input) == 192)),
  )

  end spec

end Day25Test
