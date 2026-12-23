package aoc2026.day03

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val oneSquare = Seq(
    """#...#
      |.....
      |.....
      |.....
      |#...#""".stripMargin,
    """.#..#
      |.....
      |.....
      |.#..#
      |.....""".stripMargin,
    """.....
      |.....
      |.##..
      |.##..
      |.....""".stripMargin,
    """#.###
      |.##.#
      |##.##
      |.#.#.
      |.##.#""".stripMargin,
  )

  private val twoSquares = Seq(
    """#..#
      |.##.
      |.##.
      |#..#""".stripMargin,
    """#...#
      |.....
      |..#.#
      |.....
      |#.#.#""".stripMargin,
    """#...#..
      |.......
      |..#...#
      |.......
      |#...#..
      |.......
      |..#...#""".stripMargin,
    """.##..
      |.##.#
      |.....
      |#.##.
      |..##.""".stripMargin,
  )

  private val fiveSquares = """#.#.#
                              |.....
                              |#.#.#
                              |.....
                              |#.#.#""".stripMargin

  private val thirtySquares = """#####
                                |#####
                                |#####
                                |#####
                                |#####""".stripMargin

  private def errorMessage(result: Either[AocError, Forest]): Option[String] = result match
    case Left(AocError.ParseError(_, message))   => Some(message)
    case Left(AocError.ValidationError(message)) => Some(message)
    case Left(AocError.FileReadError(_, _))      => None
    case Right(_)                                => None

  private def countOf(text: String): Option[Long] = parse("sample", text).toOption.map(part1)

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - official example shape"):
      assertTrue(parse("sample", fiveSquares).exists(forest =>
        heightOf(forest) == 5 && widthOf(forest) == 5 && hasTree(forest, 0, 0) &&
          !hasTree(forest, 1, 0) && !hasTree(forest, 5, 5)
      ))
    ,
    test("parse - ragged row rejected"):
      val text = "##.\n##\n"
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("map row length")))
    ,
    test("parse - unknown symbol rejected"):
      val text = "##.\n#.#\n#x#\n"
      assertTrue(
        errorMessage(parse("sample", text)).exists(_.contains("expected only '#' and '.'"))
      )
    ,
    test("parse - empty input rejected"):
      assertTrue(errorMessage(parse("sample", "")).contains("expected at least one map row"))
    ,
    test("parse - trailing whitespace rejected"):
      val text = "##. \n#.#\n"
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("map row length")))
    ,
    test("part1 - each single-square example has one square"):
      assertTrue(oneSquare.forall(map => countOf(map).contains(1L)))
    ,
    test("part1 - each two-square example has two squares"):
      assertTrue(twoSquares.forall(map => countOf(map).contains(2L)))
    ,
    test("part1 - sparse lattice example has five squares"):
      assertTrue(countOf(fiveSquares).contains(5L))
    ,
    test("part1 - full five by five map has thirty squares"):
      assertTrue(countOf(thirtySquares).contains(30L))
    ,
    test("part1 - empty map has no squares"):
      assertTrue(countOf(".....\n.....\n").contains(0L))
    ,
    test("part1 - single tree has no squares"):
      assertTrue(countOf("#").contains(0L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day03.txt")
        .map(forest => assertTrue(heightOf(forest) == 141, widthOf(forest) == 141))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day03-missing.txt").either.map { result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day03-missing.txt", _) => true
          case _                                                     => false
        })
      }
    ,
    test("part1 - real input"):
      readFile("inputs/Day03.txt").map(forest => assertTrue(part1(forest) == 270L)),
  )
  end spec

end Day03Test
