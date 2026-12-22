package aoc2023.day22

import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val example: String = """1,0,1~1,2,1
                                  |0,0,2~2,0,2
                                  |0,2,3~2,2,3
                                  |0,0,4~0,2,4
                                  |2,0,5~2,2,5
                                  |0,1,6~2,1,6
                                  |1,1,8~1,1,9""".stripMargin

  private def parsed(input: String): Option[Seq[Brick]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse reads the official example"):
      assertTrue(
        parsed(example).map(_.length) == Some(7),
        parsed(example).flatMap(_.headOption) == Some(Brick(1, 1, 0, 2, 1, 1)),
        parsed(example).flatMap(_.lastOption) == Some(Brick(1, 1, 1, 1, 8, 9)),
      )
    ,
    test("parse orders the endpoints of a brick low to high"):
      assertTrue(parse("test", "0,2,1~0,0,1") == Right(Seq(Brick(0, 0, 0, 2, 1, 1))))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing tilde"):
      assertTrue(parse("test", "1,0,1").isLeft)
    ,
    test("parse rejects a coordinate with too few fields"):
      assertTrue(parse("test", "1,0~1,2,1").isLeft)
    ,
    test("parse rejects a non-integer coordinate"):
      assertTrue(parse("test", "1,0,x~1,2,1").isLeft)
    ,
    test("parse rejects a solid block instead of a line"):
      assertTrue(parse("test", "0,0,1~2,2,2").isLeft)
    ,
    test("parse rejects a brick below the ground"):
      assertTrue(parse("test", "0,0,0~0,0,0").isLeft)
    ,
    test("settle drops the official example onto the ground and lower bricks"):
      assertTrue(
        parsed(example).map(bricks => settle(bricks).map(_.zMin)) == Some(Seq(1, 2, 2, 3, 3, 4, 5)),
        parsed(example).map(bricks => settle(bricks).lastOption) ==
          Some(Some(Brick(1, 1, 1, 1, 5, 6))),
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(5))
    ,
    test("part1 counts every brick when none uniquely supports another"):
      assertTrue(part1(Seq(Brick(0, 0, 0, 0, 1, 1), Brick(1, 1, 0, 0, 1, 1))) == 2)
    ,
    test("part1 sees a tall brick as the supporter of the brick resting on its top"):
      assertTrue(parse("test", "0,0,1~0,0,3\n0,0,4~1,0,4").toOption.map(part1) == Some(1))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(7))
    ,
    test("part2 counts no falling bricks for a single brick"):
      assertTrue(parse("test", "0,0,1~0,0,1").toOption.map(part2) == Some(0))
    ,
    test("part2 cascades through a vertical stack"):
      assertTrue(
        parse("test", "0,0,1~0,0,1\n0,0,2~0,0,2\n0,0,3~0,0,3").toOption.map(part2) == Some(3)
      )
    ,
    test("real input: part1"):
      for
        bricks <- readFile("inputs/Day22.txt")
        result = part1(bricks)
      yield assertTrue(result == 485)
    ,
    test("real input: part2"):
      for
        bricks <- readFile("inputs/Day22.txt")
        result = part2(bricks)
      yield assertTrue(result == 74594),
  )
  end spec

end Day22Test
