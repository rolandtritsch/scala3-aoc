package aoc2017.day11

import zio.Scope
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  def spec: Spec[Environment & (TestEnvironment & Scope), Any] = suite("Day11")(
    test("part1 examples") {
      val ex1 = parse("test", "ne,ne,ne").map(part1)
      val ex2 = parse("test", "ne,ne,sw,sw").map(part1)
      val ex3 = parse("test", "ne,ne,s,s").map(part1)
      val ex4 = parse("test", "se,sw,se,sw,sw").map(part1)
      assertTrue(ex1 == Right(3), ex2 == Right(0), ex3 == Right(2), ex4 == Right(3))
    }
  )
  end spec

end Day11Test
