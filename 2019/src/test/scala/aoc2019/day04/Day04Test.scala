package aoc2019.day04

import aoc2019.util.AocError
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day04")(
    test("111111 meets criteria")(assertTrue(isValidPassword(111111))),
    test("223450 does not meet criteria (decreasing digits)")(assertTrue(!isValidPassword(223450))),
    test("123789 does not meet criteria (no double)")(assertTrue(!isValidPassword(123789))),
    test("112233 meets part2 criteria")(assertTrue(isValidPasswordPart2(112233))),
    test("123444 does not meet part2 criteria (triple)")(assertTrue(!isValidPasswordPart2(123444))),
    test("111122 meets part2 criteria (has double 22)")(assertTrue(isValidPasswordPart2(111122))),
    test("parse valid range") {
      assertTrue(parse("test", "128392-643281") == Right(PasswordRange(128392, 643281)))
    },
    test("parse rejects missing dash")(assertTrue(parse("test", "123456").isLeft)),
    test("parse rejects non-numeric")(assertTrue(parse("test", "abc-def").isLeft)),
  )

  end spec

end Day04Test
