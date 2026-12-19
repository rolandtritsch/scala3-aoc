package aoc2018.day25

import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example1 = """0,0,0,0
                           |3,0,0,0
                           |0,3,0,0
                           |0,0,3,0
                           |0,0,0,3
                           |0,0,0,6
                           |9,0,0,0
                           |12,0,0,0""".stripMargin

  private val example2 = """-1,2,2,0
                           |0,0,2,-2
                           |0,0,0,-2
                           |-1,2,0,0
                           |-2,-2,-2,2
                           |3,0,2,-1
                           |-1,3,2,2
                           |-1,0,-1,0
                           |0,2,1,-2
                           |3,0,0,0""".stripMargin

  private val example3 = """1,-1,0,1
                           |2,0,-1,0
                           |3,2,-1,0
                           |0,0,3,1
                           |0,0,-1,-1
                           |2,3,-2,0
                           |-2,2,0,0
                           |2,-2,0,-1
                           |1,-1,0,-1
                           |3,2,0,2""".stripMargin

  private val example4 = """1,-1,-1,-2
                           |-2,-2,0,1
                           |0,2,1,3
                           |-2,3,-2,1
                           |0,2,3,-2
                           |-1,-1,1,-2
                           |0,-2,-1,0
                           |-2,2,3,-1
                           |1,2,2,0
                           |-1,-2,0,-2""".stripMargin

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse - rejects empty input"):
      assertTrue(parsePoint("test", "", 1).isLeft)
    ,
    test("parse - single point"):
      assertTrue(parsePoint("test", "0,0,0,0", 1) == Right(Point(0, 0, 0, 0)))
    ,
    test("parse - example 1"):
      assertTrue(parse("example1", example1).map(_.length) == Right(8))
    ,
    test("part1 - example 1 - 2 constellations"):
      assertTrue(parse("example1", example1).map(part1) == Right(2))
    ,
    test("part1 - example 2 - 4 constellations"):
      assertTrue(parse("example2", example2).map(part1) == Right(4))
    ,
    test("part1 - example 3 - 3 constellations"):
      assertTrue(parse("example3", example3).map(part1) == Right(3))
    ,
    test("part1 - example 4 - 8 constellations"):
      assertTrue(parse("example4", example4).map(part1) == Right(8))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day25.txt").map(points => assertTrue(part1(points) == 428)),
  )
  end spec

end Day25Test
