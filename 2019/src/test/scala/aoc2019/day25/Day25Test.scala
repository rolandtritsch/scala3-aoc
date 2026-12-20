package aoc2019.day25

import zio.*
import zio.test.*

object Day25Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day25")(
    test("parse works") {
      val result = parse("test", "1,2,3")
      assertTrue(result == Right(Input(Memory(1L, 2L, 3L))))
    },
    test("parse invalid token") {
      val result = parse("test", "1,abc,3")
      assertTrue(result.isLeft)
    },
  )
  end spec

end Day25Test
