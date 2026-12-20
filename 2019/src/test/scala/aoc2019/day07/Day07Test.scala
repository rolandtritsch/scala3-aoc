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
    test("part2 example 1: max thruster signal 139629729 from 9,8,7,6,5") {
      val program = Memory(
        3, 26, 1001, 26, -4, 26, 3, 27, 1002, 27, 2, 27, 1, 27, 26, 27, 4, 27, 1001, 28, -1, 28,
        1005, 28, 6, 99, 0, 0, 5,
      )
      assertTrue(part2(Input(program)) == 139629729)
    },
    test("part2 example 2: max thruster signal 18216 from 9,7,8,5,6") {
      val program = Memory(
        3, 52, 1001, 52, -5, 52, 3, 53, 1, 52, 56, 54, 1007, 54, 5, 55, 1005, 55, 26, 1001, 54, -5,
        54, 1105, 1, 12, 1, 53, 54, 53, 1008, 54, 0, 55, 1001, 55, 1, 55, 2, 53, 55, 53, 4, 53,
        1001, 56, -1, 56, 1005, 56, 6, 99, 0, 0, 0, 0, 10,
      )
      assertTrue(part2(Input(program)) == 18216)
    },
  )
  end spec

end Day07Test
