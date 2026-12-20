package aoc2019.day05

import aoc2019.util.AocError
import zio.test.*

object Day05Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day05")(
    test("parse single value")(assertTrue(parse("test", "42") == Right(Input(Memory(42))))),
    test("parse comma-separated values") {
      assertTrue(parse("test", "1,2,3") == Right(Input(Memory(1, 2, 3))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-numeric token")(assertTrue(parse("test", "1,abc,3").isLeft)),
    test("position mode and immediate mode with multiply") {
      // 1002,4,3,4,33 - multiply with mixed modes
      assertTrue(execute(Memory(1002, 4, 3, 4, 33), Seq.empty).memory(4) == 99)
    },
    test("example: input-then-output program") {
      // 3,0,4,0,99 takes input, outputs it, halts
      val result = execute(Memory(3, 0, 4, 0, 99), Seq(42))
      assertTrue(result.outputs == Seq(42))
    },
    test("example: using immediate mode") {
      // 1101,100,-1,4,0 - add 100 + -1, store at position 4
      assertTrue(execute(Memory(1101, 100, -1, 4, 0), Seq.empty).memory(4) == 99)
    },
    test("negative values work in immediate mode") {
      // 1101, 100, -1, 4, 0
      val result = execute(Memory(1101, 100, -1, 4, 0), Seq.empty)
      assertTrue(result.memory(4) == 99)
    },
    test("output in position mode") {
      // 4,3,99,42 - output the value at position 3 (42)
      val result = execute(Memory(4, 3, 99, 42), Seq.empty)
      assertTrue(result.outputs == Seq(42))
    },
    test("output in immediate mode") {
      // 104,42,99 - output 42 directly
      val result = execute(Memory(104, 42, 99), Seq.empty)
      assertTrue(result.outputs == Seq(42))
    },
    test("jump-if-true: non-zero triggers jump (position mode)") {
      // 3,12,6,12,15,1,13,14,13,4,13,99,-1,0,1,9
      // Using position mode: if input != 0, jump to position 9 (which outputs 1 then halts)
      val program = Memory(3, 12, 6, 12, 15, 1, 13, 14, 13, 4, 13, 99, -1, 0, 1, 9)
      val result = execute(program, Seq(1))
      assertTrue(result.outputs == Seq(1))
    },
    test("jump-if-true: zero does not trigger jump (position mode)") {
      // 3,12,6,12,15,1,13,14,13,4,13,99,-1,0,1,9
      // Using position mode: if input == 0, no jump, outputs 0 then halts
      val program = Memory(3, 12, 6, 12, 15, 1, 13, 14, 13, 4, 13, 99, -1, 0, 1, 9)
      val result = execute(program, Seq(0))
      assertTrue(result.outputs == Seq(0))
    },
    test("jump-if-true: non-zero triggers jump (immediate mode)") {
      // 3,3,1105,-1,9,1101,0,0,12,4,12,99,1
      val program = Memory(3, 3, 1105, -1, 9, 1101, 0, 0, 12, 4, 12, 99, 1)
      val result = execute(program, Seq(1))
      assertTrue(result.outputs == Seq(1))
    },
    test("jump-if-true: zero does not trigger jump (immediate mode)") {
      // 3,3,1105,-1,9,1101,0,0,12,4,12,99,1
      val program = Memory(3, 3, 1105, -1, 9, 1101, 0, 0, 12, 4, 12, 99, 1)
      val result = execute(program, Seq(0))
      assertTrue(result.outputs == Seq(0))
    },
    test("equals using position mode") {
      // 3,9,8,9,10,9,4,9,99,-1,8 - output 1 if input == 8 else 0
      val program = Memory(3, 9, 8, 9, 10, 9, 4, 9, 99, -1, 8)
      assertTrue(execute(program, Seq(8)).outputs == Seq(1))
      assertTrue(execute(program, Seq(7)).outputs == Seq(0))
    },
    test("less than using position mode") {
      // 3,9,7,9,10,9,4,9,99,-1,8 - output 1 if input < 8 else 0
      val program = Memory(3, 9, 7, 9, 10, 9, 4, 9, 99, -1, 8)
      assertTrue(execute(program, Seq(7)).outputs == Seq(1))
      assertTrue(execute(program, Seq(8)).outputs == Seq(0))
    },
    test("equals using immediate mode") {
      // 3,3,1108,-1,8,3,4,3,99 - output 1 if input == 8 else 0
      val program = Memory(3, 3, 1108, -1, 8, 3, 4, 3, 99)
      assertTrue(execute(program, Seq(8)).outputs == Seq(1))
      assertTrue(execute(program, Seq(7)).outputs == Seq(0))
    },
    test("less than using immediate mode") {
      // 3,3,1107,-1,8,3,4,3,99 - output 1 if input < 8 else 0
      val program = Memory(3, 3, 1107, -1, 8, 3, 4, 3, 99)
      assertTrue(execute(program, Seq(7)).outputs == Seq(1))
      assertTrue(execute(program, Seq(8)).outputs == Seq(0))
    },
    test("larger example: output 999 if below 8, 1000 if equal, 1001 if above") {
      val program = Memory(
        3, 21, 1008, 21, 8, 20, 1005, 20, 22, 107, 8, 21, 20, 1006, 20, 31, 1106, 0, 36, 98, 0, 0,
        1002, 21, 125, 20, 4, 20, 1105, 1, 46, 104, 999, 1105, 1, 46, 1101, 1000, 1, 20, 4, 20,
        1105, 1, 46, 98, 99,
      )
      assertTrue(execute(program, Seq(7)).outputs == Seq(999))
      assertTrue(execute(program, Seq(8)).outputs == Seq(1000))
      assertTrue(execute(program, Seq(9)).outputs == Seq(1001))
    },
  )
  end spec

end Day05Test
