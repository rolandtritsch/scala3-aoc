package aoc2019.day02

import aoc2019.util.AocError
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day02")(
    test("run examples from problem statement") {
      assertTrue(
        execute(Memory(1, 0, 0, 0, 99)).value == Vector(2, 0, 0, 0, 99),
        execute(Memory(2, 3, 0, 3, 99)).value == Vector(2, 3, 0, 6, 99),
        execute(Memory(2, 4, 4, 5, 99, 0)).value == Vector(2, 4, 4, 5, 99, 9801),
        execute(Memory(1, 1, 1, 4, 99, 5, 6, 0, 99)).value == Vector(30, 1, 1, 4, 2, 5, 6, 0, 99),
      )
    },
    test("run larger example") {
      assertTrue(
        execute(Memory(1, 9, 10, 3, 2, 3, 11, 0, 99, 30, 40, 50)).value ==
          Vector(3500, 9, 10, 70, 2, 3, 11, 0, 99, 30, 40, 50)
      )
    },
    test("parse single value")(assertTrue(parse("test", "42") == Right(Input(Memory(42))))),
    test("parse comma-separated values") {
      assertTrue(parse("test", "1,2,3") == Right(Input(Memory(1, 2, 3))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-numeric token")(assertTrue(parse("test", "1,abc,3").isLeft)),
  )
  end spec

end Day02Test
