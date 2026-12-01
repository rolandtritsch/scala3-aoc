package aoc2017.day20

import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val part1Answer = 243

  private val part2Answer = 648

  private val example = """p=<3,0,0>, v=<2,0,0>, a=<-1,0,0>
                          |p=<4,0,0>, v=<0,0,0>, a=<-2,0,0>""".stripMargin

  private val collisionExample = """p=<-6,0,0>, v=<3,0,0>, a=<0,0,0>
                                   |p=<-4,0,0>, v=<2,0,0>, a=<0,0,0>
                                   |p=<-2,0,0>, v=<1,0,0>, a=<0,0,0>
                                   |p=<3,0,0>, v=<-1,0,0>, a=<0,0,0>""".stripMargin

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects a malformed particle"):
      assertTrue(parse("sample", "p=<1,2>, v=<3,4,5>, a=<6,7,8>").isLeft)
    ,
    test("part1 - example chooses particle 0"):
      val input = parse("example", example).toOption.get
      assertTrue(part1(input) == 0)
    ,
    test("part1 - real input"):
      readFile("inputs/Day20.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example leaves one particle"):
      val input = parse("example", collisionExample).toOption.get
      assertTrue(part2(input) == 1)
    ,
    test("part2 - real input"):
      readFile("inputs/Day20.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day20Test
