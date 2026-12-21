package aoc2021.day25

import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example = """v...>>.vv>
                          |.vv>>.vv..
                          |>>.>v>...v
                          |>>v>>.>.v.
                          |v>v.vv.v..
                          |>.>>..v...
                          |.vv..>.>v.
                          |v.v..>>v.v
                          |....v..v.>""".stripMargin

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse accepts the official example"):
      val parsed = parse("test", example)
      assertTrue(
        parsed.map(_.floor.width) == Right(10),
        parsed.map(_.floor.height) == Right(9),
        parsed.map(_.floor.cells.count(_ == Cell.EastFacing)) == Right(23),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input"):
      assertTrue(parse("test", "").isLeft)
    ,
    test("parse rejects ragged rows"):
      assertTrue(parse("test", example.replace(".vv>>.vv..", ".vv>>")).isLeft)
    ,
    test("parse rejects an unexpected cell"):
      assertTrue(parse("test", example.replace(".vv>>.vv..", ".vv>>.vv.x")).isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).map(part1) == Right(58))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day25.txt")
        result = part1(input)
      yield assertTrue(result == 471),
  )
  end spec

end Day25Test
