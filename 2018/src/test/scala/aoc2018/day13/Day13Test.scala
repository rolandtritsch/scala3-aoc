package aoc2018.day13

import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val part1Answer = "136,36"

  private val exampleLines = Seq(
    "/->-\\",
    "|   |  /----\\",
    "| /-+--+-\\  |",
    "| | |  | v  |",
    "\\-+-/  \\-+--/",
    "  \\------/",
  )

  def spec: Spec[Any, Any] = suite("Day13")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects unknown symbols"):
      assertTrue(parse("sample", "#").isLeft)
    ,
    test("parse - rejects a map with no carts"):
      assertTrue(parse("sample", "-\n|").isLeft)
    ,
    test("parse - captures a cart around an intersection"):
      val parsed = parse("sample", "  |\n->+--\n  |\n")
      assertTrue(
        parsed.map(_.tracks) == Right(Map(
          Pos(2, 0) -> Track.Vertical,
          Pos(0, 1) -> Track.Horizontal,
          Pos(1, 1) -> Track.Horizontal,
          Pos(2, 1) -> Track.Intersection,
          Pos(3, 1) -> Track.Horizontal,
          Pos(4, 1) -> Track.Horizontal,
          Pos(2, 2) -> Track.Vertical,
        )) && parsed.map(_.carts) == Right(Seq(Cart(Pos(1, 1), Direction.Right, 0)))
      )
    ,
    test("part1 - two carts collide head-on"):
      assertTrue(parse("sample", ">-<").map(part1) == Right("1,0"))
    ,
    test("part1 - vertical head-on collision"):
      assertTrue(parse("sample", "  |\n  v\n  |\n  ^\n  |").map(part1) == Right("2,2"))
    ,
    test("part1 - example"):
      assertTrue(parse("sample", exampleLines.mkString("\n")).map(part1) == Right("7,3"))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day13.txt").map(mine => assertTrue(part1(mine) == part1Answer)),
  )
  end spec

end Day13Test
