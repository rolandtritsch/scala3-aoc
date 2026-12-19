package aoc2019.day07

import aoc2019.day05.Memory
import aoc2019.util.AocError
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day07")(
    test("parse single value")(assertTrue(parse("test", "42") == Right(Input(Memory(42))))),
    test("parse comma-separated values") {
      assertTrue(parse("test", "1,2,3") == Right(Input(Memory(1, 2, 3))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-numeric token")(assertTrue(parse("test", "1,abc,3").isLeft)),
    test("example 1: max thruster signal 43210 from 4,3,2,1,0") {
      val program = Memory(3, 15, 3, 16, 1002, 16, 10, 16, 1, 16, 15, 15, 4, 15, 99, 0, 0)
      assertTrue(part1(Input(program)) == 43210)
    },
    test("example 2: max thruster signal 54321 from 0,1,2,3,4") {
      val program = Memory(
        3, 23, 3, 24, 1002, 24, 10, 24, 1002, 23, -1, 23, 101, 5, 23, 23, 1, 24, 23, 23, 4, 23, 99,
        0, 0,
      )
      assertTrue(part1(Input(program)) == 54321)
    },
    test("example 3: max thruster signal 65210 from 1,0,4,3,2") {
      val program = Memory(
        3, 31, 3, 32, 1002, 32, 10, 32, 1001, 31, -2, 31, 1007, 31, 0, 33, 1002, 33, 7, 33, 1, 33,
        31, 31, 1, 32, 31, 31, 4, 31, 99, 0, 0, 0,
      )
      assertTrue(part1(Input(program)) == 65210)
    },
  )
  end spec

end Day07Test
