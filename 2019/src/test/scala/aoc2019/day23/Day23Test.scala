package aoc2019.day23

import zio.*
import zio.test.*

object Day23Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day23")(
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

end Day23Test
