package aoc2022.day19

import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val blueprint1 =
    "Blueprint 1: Each ore robot costs 4 ore. Each clay robot costs 2 ore. " +
      "Each obsidian robot costs 3 ore and 14 clay. Each geode robot costs 2 ore and 7 obsidian."

  private val blueprint2 =
    "Blueprint 2: Each ore robot costs 2 ore. Each clay robot costs 3 ore. " +
      "Each obsidian robot costs 3 ore and 8 clay. Each geode robot costs 3 ore and 12 obsidian."

  private val example = s"$blueprint1\n$blueprint2"

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse reads the official example"):
      assertTrue(
        parsed(example).map(_.blueprints.map(blueprint => blueprintIdValue(blueprint.id))) ==
          Some(Seq(1, 2)),
        parsed(example).flatMap(_.blueprints.headOption).exists(blueprint =>
          blueprint.oreRobot == Cost(4, 0, 0) && blueprint.clayRobot == Cost(2, 0, 0) &&
            blueprint.obsidianRobot == Cost(3, 14, 0) && blueprint.geodeRobot == Cost(2, 0, 7)
        ),
        parsed(example).flatMap(_.blueprints.lastOption).exists(blueprint =>
          blueprint.oreRobot == Cost(2, 0, 0) && blueprint.clayRobot == Cost(3, 0, 0) &&
            blueprint.obsidianRobot == Cost(3, 8, 0) && blueprint.geodeRobot == Cost(3, 0, 12)
        ),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line"):
      assertTrue(parse("test", s"$blueprint1\n\n$blueprint2").isLeft)
    ,
    test("parse rejects a duplicate blueprint id"):
      assertTrue(parse("test", s"$blueprint1\n$blueprint1").isLeft)
    ,
    test("parse rejects a non-positive blueprint id"):
      assertTrue(parse("test", blueprint1.replace("Blueprint 1:", "Blueprint 0:")).isLeft)
    ,
    test("parse rejects a malformed blueprint line"):
      assertTrue(parse("test", blueprint1.replace("7 obsidian.", "7 obsidian")).isLeft)
    ,
    test("maxGeodes matches the official example"):
      val geodes = parsed(example).toSeq.flatMap(_.blueprints).map(maxGeodes(_, 24))
      assertTrue(geodes == Seq(9, 12))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(33))
    ,
    test("maxGeodes matches the official 32-minute example"):
      val geodes = parsed(example).toSeq.flatMap(_.blueprints).map(maxGeodes(_, 32))
      assertTrue(geodes == Seq(56, 62))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(3472L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day19.txt")
        result = part1(input)
      yield assertTrue(result == 1413)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day19.txt")
        result = part2(input)
      yield assertTrue(result == 21080L),
  )
  end spec

end Day19Test
