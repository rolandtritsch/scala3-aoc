package aoc2019.day09

import aoc2019.util.AocError
import zio.*
import zio.test.*

object Day09Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day09")(
    test("parse single value")(assertTrue(parse("test", "42") == Right(Input(Memory(42L))))),
    test("parse comma-separated values") {
      assertTrue(parse("test", "1,2,3") == Right(Input(Memory(1L, 2L, 3L))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-numeric token")(assertTrue(parse("test", "1,abc,3").isLeft)),
    test("parse accepts large numbers") {
      assertTrue(parse("test", "1102,34915192,34915192,7,4,7,99,0").isRight)
    },
    test("example: self-replicating program") {
      // 109,1,204,-1,1001,100,1,100,1008,100,16,101,1006,101,0,99 produces a copy of itself
      val program = Memory(
        109L, 1L, 204L, -1L, 1001L, 100L, 1L, 100L, 1008L, 100L, 16L, 101L, 1006L, 101L, 0L, 99L,
      )
      val result = execute(program, Seq.empty)
      assertTrue(
        result.outputs == Seq(
          109L, 1L, 204L, -1L, 1001L, 100L, 1L, 100L, 1008L, 100L, 16L, 101L, 1006L, 101L, 0L, 99L,
        )
      )
    },
    test("example: 16-digit number output") {
      // 1102,34915192,34915192,7,4,7,99,0 should output a 16-digit number
      val program = Memory(1102L, 34915192L, 34915192L, 7L, 4L, 7L, 99L, 0L)
      val result = execute(program, Seq.empty)
      assertTrue(result.outputs.length == 1)
      assertTrue(result.outputs.last.toString.length == 16)
    },
    test("example: output large number") {
      // 104,1125899906842624,99 should output 1125899906842624
      val program = Memory(104L, 1125899906842624L, 99L)
      val result = execute(program, Seq.empty)
      assertTrue(result.outputs == Seq(1125899906842624L))
    },
    test("relative base adjustment") {
      // 109,5,204,-3,99 - sets relative base to 5 (immediate mode), then outputs
      // memory at position (5 + (-3)) = 2, which initially contains value 204
      // But after the output, we can check that the output is what's at position 2
      val program = Memory(109L, 5L, 204L, -3L, 99L, 0L, 0L, 42L)
      val result = execute(program, Seq.empty)
      // At pc=2, instruction=204, mode=2 (relative): output memory(5 + (-3)) = memory(2) = 204
      // (Not 42 — that's at position 7)
      assertTrue(result.outputs == Seq(204L))
    },
    test("relative mode read from expanded memory") {
      // 109,10,204,-3,99,0,0,42,0,0,0,0,0,0
      // Sets relative base to 10 (immediate mode), then outputs memory at 10 + (-3) = 7
      // Position 7 has value 42
      val program = Memory(109L, 10L, 204L, -3L, 99L, 0L, 0L, 42L, 0L, 0L, 0L, 0L, 0L, 0L)
      val result = execute(program, Seq.empty)
      assertTrue(result.outputs == Seq(42L))
    },
    test("part2: sensor boost produces the distress signal coordinates") {
      // The BOOST program in sensor boost mode (input 2) produces the distress signal coordinates
      for
        input <- readFile("inputs/Day09.txt")
        result = execute(input.program, Seq(2L))
      yield assertTrue(result.outputs.length == 1) && assertTrue(result.outputs.last == 78869L)
    },
  )
  end spec

end Day09Test
