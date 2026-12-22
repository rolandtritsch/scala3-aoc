package aoc2023.day08

import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example: String = """RL

                                  |AAA = (BBB, CCC)
                                  |BBB = (DDD, EEE)
                                  |CCC = (ZZZ, GGG)
                                  |DDD = (DDD, DDD)
                                  |EEE = (EEE, EEE)
                                  |GGG = (GGG, GGG)
                                  |ZZZ = (ZZZ, ZZZ)""".stripMargin

  private val exampleSixSteps: String = """LLR
                                          |
                                          |AAA = (BBB, BBB)
                                          |BBB = (AAA, ZZZ)
                                          |ZZZ = (ZZZ, ZZZ)""".stripMargin

  private val ghostExample: String = """LR

                                       |11A = (11B, XXX)
                                       |11B = (XXX, 11Z)
                                       |11Z = (11B, XXX)
                                       |22A = (22B, XXX)
                                       |22B = (22C, 22C)
                                       |22C = (22Z, 22Z)
                                       |22Z = (22B, 22B)
                                       |XXX = (XXX, XXX)""".stripMargin

  private def parsed(input: String): Option[Wasteland] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists { wasteland =>
        wasteland.instructions == Seq(Direction.Right, Direction.Left) &&
        wasteland.routes.size == 7 && wasteland.routes.get(startNode)
          .map(route => (nodeLabel(route.left), nodeLabel(route.right))) == Some(("BBB", "CCC")) &&
        wasteland.routes.get(goalNode)
          .map(route => (nodeLabel(route.left), nodeLabel(route.right))) == Some(("ZZZ", "ZZZ"))
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty instruction line"):
      assertTrue(parse("test", "\nAAA = (BBB, BBB)").isLeft)
    ,
    test("parse rejects an invalid instruction character"):
      assertTrue(parse("test", "XL\nAAA = (BBB, BBB)").isLeft)
    ,
    test("parse rejects a malformed route line"):
      assertTrue(parse("test", "RL\nAAA = (BBB, BBB").isLeft)
    ,
    test("parse rejects an invalid node label"):
      assertTrue(parse("test", "RL\nAA- = (BBB, BBB)\nBBB = (AAA, AAA)").isLeft)
    ,
    test("parse accepts digits in node labels"):
      assertTrue(parse("test", ghostExample).isRight)
    ,
    test("parse rejects duplicate route definitions"):
      assertTrue(parse("test", "RL\nAAA = (BBB, BBB)\nAAA = (BBB, BBB)\nBBB = (BBB, BBB)").isLeft)
    ,
    test("parse rejects a route pointing at an undefined node"):
      assertTrue(parse("test", "RL\nAAA = (BBB, CCC)").isLeft)
    ,
    test("parse ignores blank lines between routes"):
      assertTrue(parse("test", "RL\n\nAAA = (BBB, BBB)\n\nBBB = (BBB, BBB)\n").isRight)
    ,
    test("part1 returns None for empty instructions"):
      assertTrue(part1(Wasteland(Seq.empty, Map.empty)) == None)
    ,
    test("part1 returns None when the walk cycles without ZZZ"):
      val input = """R
                    |
                    |AAA = (BBB, BBB)
                    |BBB = (BBB, BBB)
                    |ZZZ = (ZZZ, ZZZ)""".stripMargin
      assertTrue(parsed(input).flatMap(part1) == None)
    ,
    test("part1 matches the official two-step example"):
      assertTrue(parsed(example).flatMap(part1) == Some(2))
    ,
    test("part1 matches the official six-step example"):
      assertTrue(parsed(exampleSixSteps).flatMap(part1) == Some(6))
    ,
    test("part2 returns None for empty instructions"):
      assertTrue(part2(Wasteland(Seq.empty, Map.empty)) == None)
    ,
    test("part2 returns None when no node ends with A"):
      assertTrue(parsed("RL\nZZZ = (ZZZ, ZZZ)").flatMap(part2) == None)
    ,
    test("part2 returns None when a ghost never reaches a Z node"):
      val input = """R
                    |
                    |11A = (11B, 11B)
                    |11B = (11A, 11A)""".stripMargin
      assertTrue(parsed(input).flatMap(part2) == None)
    ,
    test("part2 matches the official six-step ghost example"):
      assertTrue(parsed(ghostExample).flatMap(part2) == Some(6))
    ,
    test("part2 finds the least common multiple of the ghost arrivals"):
      val input = """L
                    |
                    |A2A = (A2B, A2B)
                    |A2B = (A2Z, A2Z)
                    |A2Z = (A2B, A2B)
                    |B3A = (B3B, B3B)
                    |B3B = (B3C, B3C)
                    |B3C = (B3Z, B3Z)
                    |B3Z = (B3B, B3B)""".stripMargin
      assertTrue(parsed(input).flatMap(part2) == Some(6))
    ,
    test("real input: part1"):
      for
        wasteland <- readFile("inputs/Day08.txt")
        result = part1(wasteland)
      yield assertTrue(result == Some(14893))
    ,
    test("real input: part2"):
      for
        wasteland <- readFile("inputs/Day08.txt")
        result = part2(wasteland)
      yield assertTrue(result == Some(10241191004509L)),
  )
  end spec

end Day08Test
