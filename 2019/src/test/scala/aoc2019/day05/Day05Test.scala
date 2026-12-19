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
      assertTrue(
        execute(Memory(1002, 4, 3, 4, 33), Seq.empty).memory(4) == 99
      )
    },
    test("example: input-then-output program") {
      // 3,0,4,0,99 takes input, outputs it, halts
      val result = execute(Memory(3, 0, 4, 0, 99), Seq(42))
      assertTrue(result.outputs == Seq(42))
    },
    test("example: using immediate mode") {
      // 1101,100,-1,4,0 - add 100 + -1, store at position 4
      assertTrue(
        execute(Memory(1101, 100, -1, 4, 0), Seq.empty).memory(4) == 99
      )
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
  )
  end spec

end Day05Test