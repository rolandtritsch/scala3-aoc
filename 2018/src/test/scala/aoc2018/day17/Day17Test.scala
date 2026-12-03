package aoc2018.day17

import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val part1Answer = 38364
  private val part2Answer = 30551

  private val example = """x=495, y=2..7
                          |y=7, x=495..501
                          |x=501, y=3..7
                          |x=498, y=2..4
                          |x=506, y=1..2
                          |x=498, y=10..13
                          |x=504, y=10..13
                          |y=13, x=498..504
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day17")(
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(57))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(29))
    ,
    test("parse - accepts a vertical vein"):
      assertTrue(
        parse("sample", "x=495, y=2..7") == Right(Input(Seq(Vein.Vertical(495, 2, 7)), 2, 7))
      )
    ,
    test("parse - accepts a horizontal vein"):
      assertTrue(
        parse("sample", "y=7, x=495..501") == Right(Input(Seq(Vein.Horizontal(7, 495, 501)), 7, 7))
      )
    ,
    test("parse - normalises a reversed range"):
      assertTrue(
        parse("sample", "x=495, y=7..2") == Right(Input(Seq(Vein.Vertical(495, 2, 7)), 2, 7))
      )
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        parse("sample", "").isLeft,
        parse("sample", "x=495").isLeft,
        parse("sample", "x=495, y=2").isLeft,
        parse("sample", "z=495, y=2..7").isLeft,
        parse("sample", "x=495, y=-1..7").isLeft,
      )
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day17.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day17.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day17Test
