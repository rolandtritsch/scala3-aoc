package aoc2025.day12

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example = """0:
                          |###
                          |##.
                          |##.
                          |
                          |1:
                          |###
                          |##.
                          |.##
                          |
                          |2:
                          |.##
                          |###
                          |##.
                          |
                          |3:
                          |##.
                          |###
                          |##.
                          |
                          |4:
                          |###
                          |#..
                          |###
                          |
                          |5:
                          |###
                          |.#.
                          |###
                          |
                          |4x4: 0 0 0 0 2 0
                          |12x5: 1 0 1 0 2 2
                          |12x5: 1 0 1 0 3 2""".stripMargin

  private def footprint(coordinates: (Int, Int)*): Seq[Cell] = coordinates.map((x, y) => Cell(x, y))

  private val shape0 = Shape(0, footprint((0, 0), (1, 0), (2, 0), (0, 1), (1, 1), (0, 2), (1, 2)))

  private val shape1 = Shape(1, footprint((0, 0), (1, 0), (2, 0), (0, 1), (1, 1), (1, 2), (2, 2)))

  private val shape2 = Shape(2, footprint((1, 0), (2, 0), (0, 1), (1, 1), (2, 1), (0, 2), (1, 2)))

  private val shape3 = Shape(3, footprint((0, 0), (1, 0), (0, 1), (1, 1), (2, 1), (0, 2), (1, 2)))

  private val shape4 = Shape(4, footprint((0, 0), (1, 0), (2, 0), (0, 1), (0, 2), (1, 2), (2, 2)))

  private val shape5 = Shape(5, footprint((0, 0), (1, 0), (2, 0), (1, 1), (0, 2), (1, 2), (2, 2)))

  private val exampleFarm = Farm(
    Seq(shape0, shape1, shape2, shape3, shape4, shape5),
    Seq(
      Region(4, 4, Seq(Demand(shape4, 2))),
      Region(
        12,
        5,
        Seq(Demand(shape0, 1), Demand(shape2, 1), Demand(shape4, 2), Demand(shape5, 2)),
      ),
      Region(12, 5, Seq(Demand(shape0, 1), Demand(shape2, 1), Demand(shape4, 3), Demand(shape5, 2))),
    ),
  )

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleFarm))
    ,
    test("parse - single shape and region"):
      assertTrue(
        parse("sample", "0:\n#..\n\n2x1: 1") == Right(Farm(
          Seq(Shape(0, footprint((0, 0)))),
          Seq(Region(2, 1, Seq(Demand(Shape(0, footprint((0, 0))), 1)))),
        ))
      )
    ,
    test("parse - shape turned into its own origin"):
      assertTrue(
        parse("sample", "0:\n..#\n..#\n..#\n\n1x3: 1").map(_.shapes) ==
          Right(Seq(Shape(0, footprint((0, 0), (0, 1), (0, 2)))))
      )
    ,
    test("parse - region without requested presents has no demands"):
      assertTrue(
        parse("sample", "0:\n#..\n\n3x1: 0").map(_.regions) == Right(Seq(Region(3, 1, Seq.empty)))
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one shape"))
      )
    ,
    test("parse - shape without diagram rows"):
      assertTrue(
        parse("sample", "0:") ==
          Left(AocError.ParseError("sample", "line 1: shape '0:' has no diagram rows"))
      )
    ,
    test("parse - shape diagram split by a blank line"):
      assertTrue(
        parse("sample", "0:\n##.\n\n##.\n\n1x1: 1") ==
          Left(AocError.ParseError("sample", "line 4: expected 'WxH: counts', got '##.'"))
      )
    ,
    test("parse - invalid shape character"):
      assertTrue(
        parse("sample", "0:\n##.\n#x#") ==
          Left(AocError.ParseError("sample", "line 3: invalid shape character in '#x#'"))
      )
    ,
    test("parse - diagram rows differ in width"):
      assertTrue(
        parse("sample", "0:\n##.\n#.") ==
          Left(AocError.ParseError("sample", "line 1: shape diagram rows differ in width"))
      )
    ,
    test("parse - shape covers no cells"):
      assertTrue(
        parse("sample", "0:\n...\n...") ==
          Left(AocError.ParseError("sample", "line 1: shape covers no cells"))
      )
    ,
    test("parse - duplicate shape index"):
      assertTrue(
        parse("sample", "0:\n#..\n\n0:\n#..\n\n1x1: 1") ==
          Left(AocError.ParseError("sample", "line 4: duplicate shape index 0"))
      )
    ,
    test("parse - region without a colon"):
      assertTrue(
        parse("sample", "0:\n#..\n\n4x4") ==
          Left(AocError.ParseError("sample", "line 4: expected 'WxH: counts', got '4x4'"))
      )
    ,
    test("parse - region size with more than two dimensions"):
      assertTrue(
        parse("sample", "0:\n#..\n\n4x4x4: 1") ==
          Left(AocError.ParseError("sample", "line 4: expected WxH region size, got '4x4x4'"))
      )
    ,
    test("parse - zero width"):
      assertTrue(
        parse("sample", "0:\n#..\n\n0x4: 1") ==
          Left(AocError.ParseError("sample", "line 4: width must be positive, got '0'"))
      )
    ,
    test("parse - region without present counts"):
      assertTrue(
        parse("sample", "0:\n#..\n\n4x4:") ==
          Left(AocError.ParseError("sample", "line 4: expected present counts"))
      )
    ,
    test("parse - invalid present count"):
      assertTrue(
        parse("sample", "0:\n#..\n\n4x4: x") ==
          Left(AocError.ParseError("sample", "line 4: invalid number 'x'"))
      )
    ,
    test("parse - present count for every shape required"):
      assertTrue(
        parse("sample", "0:\n#..\n\n4x4: 1 2") ==
          Left(AocError.ParseError("sample", "line 4: expected 1 present count(s), got 2"))
      )
    ,
    test("parse - unknown shape index"):
      assertTrue(
        parse("sample", "1:\n#..\n\n4x4: 1") ==
          Left(AocError.ParseError("sample", "line 4: no shape with index 0"))
      )
    ,
    test("parse - farm without regions"):
      assertTrue(
        parse("sample", "0:\n#..") ==
          Left(AocError.ParseError("sample", "expected at least one region"))
      )
    ,
    test("orientations - count distinct rotations and flips"):
      assertTrue(
        orientations(shape0).length == 8,
        orientations(shape1).length == 8,
        orientations(shape2).length == 2,
        orientations(shape3).length == 4,
        orientations(shape4).length == 4,
        orientations(shape5).length == 2,
      )
    ,
    test("fits - rotated present in a narrow region"):
      val domino = Shape(0, footprint((0, 0), (1, 0)))
      assertTrue(fits(Region(1, 2, Seq(Demand(domino, 1)))))
    ,
    test("fits - too small by cell count"):
      val domino = Shape(0, footprint((0, 0), (1, 0)))
      assertTrue(!fits(Region(1, 1, Seq(Demand(domino, 1)))))
    ,
    test("fits - enough cells but no layout"):
      val block = Shape(0, footprint((0, 0), (1, 0), (2, 0), (0, 1), (1, 1), (2, 1)))
      assertTrue(
        fits(Region(3, 2, Seq(Demand(block, 1)))),
        fits(Region(2, 3, Seq(Demand(block, 1)))),
        !fits(Region(1, 6, Seq(Demand(block, 1)))),
      )
    ,
    test("fits - region without demands"):
      assertTrue(fits(Region(2, 2, Seq.empty)))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(2))
    ,
    test("readFile - real input"):
      readFile("inputs/Day12.txt")
        .map(farm => assertTrue(farm.shapes.length == 6, farm.regions.length == 1000))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day12-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day12-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day12.txt").map(farm => assertTrue(part1(farm) == 408)),
  )
  end spec

end Day12Test
