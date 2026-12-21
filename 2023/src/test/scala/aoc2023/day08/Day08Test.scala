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
      assertTrue(parse("test", "RL\nAA1 = (BBB, BBB)\nBBB = (AAA, AAA)").isLeft)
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
    test("real input: part1"):
      for
        wasteland <- readFile("inputs/Day08.txt")
        result = part1(wasteland)
      yield assertTrue(result == Some(14893)),
  )
  end spec

end Day08Test
