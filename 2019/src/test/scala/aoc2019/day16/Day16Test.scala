package aoc2019.day16

import aoc2019.util.AocError
import zio.test.*

object Day16Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day16")(
    test("examples from problem statement") {
      assertTrue(
        part1(Vector(
          8, 0, 8, 7, 1, 2, 2, 4, 5, 8, 5, 9, 1, 4, 5, 4, 6, 6, 1, 9, 0, 8, 3, 2, 1, 8, 6, 4, 5, 5,
          9, 5,
        )) == 24176176L,
        part1(Vector(
          1, 9, 6, 1, 7, 8, 0, 4, 2, 0, 7, 2, 0, 2, 2, 0, 9, 1, 4, 4, 9, 1, 6, 0, 4, 4, 1, 8, 9, 9,
          1, 7,
        )) == 73745418L,
        part1(Vector(
          6, 9, 3, 1, 7, 1, 6, 3, 4, 9, 2, 9, 4, 8, 6, 0, 6, 3, 3, 5, 9, 9, 5, 9, 2, 4, 3, 1, 9, 8,
          7, 3,
        )) == 52432133L,
      )
    },
    test("parse valid input") {
      assertTrue(parse("test", "12345678") == Right(Vector(1, 2, 3, 4, 5, 6, 7, 8)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects invalid characters")(assertTrue(parse("test", "12a34").isLeft)),
  )

  end spec

end Day16Test
