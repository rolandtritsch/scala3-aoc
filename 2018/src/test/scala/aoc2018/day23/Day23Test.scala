package aoc2018.day23

import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example = """pos=<0,0,0>, r=4
                          |pos=<1,0,0>, r=1
                          |pos=<4,0,0>, r=3
                          |pos=<0,2,0>, r=1
                          |pos=<0,5,0>, r=3
                          |pos=<0,0,3>, r=1
                          |pos=<1,1,1>, r=1
                          |pos=<1,1,2>, r=1
                          |pos=<1,3,1>, r=1""".stripMargin

  private val part2Example = """pos=<10,12,12>, r=2
                               |pos=<12,14,12>, r=2
                               |pos=<16,12,12>, r=4
                               |pos=<14,14,14>, r=6
                               |pos=<50,50,50>, r=200
                               |pos=<10,10,10>, r=5""".stripMargin

  private val part2ExampleAnswer = 36

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        Seq(
          "pos=0,0,0>, r=4",
          "pos=<0,0,0> r=4",
          "pos=<0,0,0>, r=-1",
          "pos=<0,0>, r=4",
          "pos=<a,0,0>, r=4",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("example", example).map(part1) == Right(7))
    ,
    test("part2 - official example"):
      assertTrue(parse("part2example", part2Example).map(part2) == Right(part2ExampleAnswer))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day23.txt").map(bots => assertTrue(part1(bots) == 232))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day23.txt").map(bots => assertTrue(part2(bots) == 82010396)),
  )
  end spec

end Day23Test
