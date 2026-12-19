package aoc2018.day24

import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val example =
    """Immune System:
      |17 units each with 5390 hit points (weak to radiation, bludgeoning) with an attack that does 4507 fire damage at initiative 2
      |989 units each with 1274 hit points (immune to fire; weak to bludgeoning, slashing) with an attack that does 25 slashing damage at initiative 3
      |
      |Infection:
      |801 units each with 4706 hit points (weak to radiation) with an attack that does 116 bludgeoning damage at initiative 1
      |4485 units each with 2961 hit points (immune to radiation; weak to fire, cold) with an attack that does 12 slashing damage at initiative 4"""
      .stripMargin

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects missing headers"):
      assertTrue(
        Seq(
          "some garbage",
          "Immune System:\n17 units each with 5390 hit points with an attack that does 4507 fire damage at initiative 2",
          "Infection:\n801 units each with 4706 hit points with an attack that does 116 bludgeoning damage at initiative 1",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - official example"):
      assertTrue(parse("example", example).map(_.length) == Right(4))
    ,
    test("part1 - official example"):
      assertTrue(parse("example", example).map(part1) == Right(5216))
    ,
    test("part2 - official example"):
      assertTrue(parse("example", example).map(part2) == Right(51))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day24.txt").map(groups => assertTrue(part1(groups) == 18346))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day24.txt").map(groups => assertTrue(part2(groups) == 8698)),
  )
  end spec

end Day24Test
