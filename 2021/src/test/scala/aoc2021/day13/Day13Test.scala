package aoc2021.day13

import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example = """6,10
                          |0,14
                          |9,10
                          |0,3
                          |10,4
                          |4,11
                          |6,0
                          |6,12
                          |4,1
                          |0,13
                          |10,12
                          |3,4
                          |3,0
                          |8,4
                          |1,10
                          |2,14
                          |8,10
                          |9,0
                          |
                          |fold along y=7
                          |fold along x=5""".stripMargin

  def spec: Spec[Any, Any] = suite("Day13")(
    test("parse reads the official example dots and folds"):
      assertTrue(
        parse("test", example).toOption
          .exists(input => input.dots.size == 18 && input.folds.length == 2)
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects input without a fold separator"):
      assertTrue(parse("test", "6,10\nfold along y=7").isLeft)
    ,
    test("parse rejects a malformed dot"):
      assertTrue(parse("test", "6;10\n\nfold along y=7").isLeft)
    ,
    test("parse rejects a negative coordinate"):
      assertTrue(parse("test", "-1,10\n\nfold along y=7").isLeft)
    ,
    test("parse rejects an invalid fold instruction"):
      assertTrue(parse("test", "6,10\n\nfold along z=7").isLeft)
    ,
    test("parse rejects input without dots")(assertTrue(parse("test", "\nfold along y=7").isLeft)),
    test("parse rejects input without folds")(assertTrue(parse("test", "6,10\n\n").isLeft)),
    test("parse reads horizontal and vertical folds in order"):
      assertTrue(
        parse("test", example).toOption
          .exists(_.folds == Seq(Fold(Axis.Horizontal, 7), Fold(Axis.Vertical, 5)))
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(part1(_) == 17))
    ,
    test("part1 merges overlapping dots after the first fold"):
      assertTrue(parse("test", "1,0\n1,2\n\nfold along y=1").toOption.exists(part1(_) == 1))
    ,
    test("part2 - decodes a glyph separated by empty columns"):
      val glyph = """0,0
                    |0,1
                    |0,2
                    |0,3
                    |0,4
                    |0,5
                    |1,5
                    |2,5
                    |3,5
                    |
                    |fold along y=10""".stripMargin
      assertTrue(parse("test", glyph).flatMap(part2) == Right("L"))
    ,
    test("part2 - rejects an unrecognized folded glyph"):
      assertTrue(parse("test", example).flatMap(part2).isLeft)
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day13.txt")
        result = part1(input)
      yield assertTrue(result == 684)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day13.txt")
        result = part2(input)
      yield assertTrue(result == Right("JRZBLGKH")),
  )
  end spec

end Day13Test
