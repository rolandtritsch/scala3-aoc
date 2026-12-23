package aoc2026.day12

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example = """Room "T":
                          |
                          |92tt9
                          |2929t
                          |TTt2T
                          |ttt29
                          |99t9t
                          |
                          |##.##
                          |##..#
                          |..#..
                          |#...#
                          |##.##
                          |
                          |
                          |Room "t":
                          |
                          |t9tt9
                          |9t2tt
                          |t9t9t
                          |tt22t
                          |9tt29
                          |
                          |##.##
                          |##..#
                          |..#..
                          |#..##
                          |##.##
                          |
                          |
                          |Room "9":
                          |
                          |92229
                          |ttt9t
                          |t2ttt
                          |t9t29
                          |9tt9t
                          |
                          |##.##
                          |###.#
                          |..#..
                          |#.###
                          |##.##
                          |
                          |
                          |Room "2":
                          |
                          |92299
                          |222t2
                          |222t2
                          |9t222
                          |29229
                          |
                          |##.##
                          |#..##
                          |..#..
                          |##..#
                          |##.##""".stripMargin

  private val minimal = """Room "T":
                          |
                          |TTT
                          |TTT
                          |TTT
                          |
                          |#.#
                          |...
                          |#.#""".stripMargin

  private def errorMessage(result: Either[AocError, Schematic]): Option[String] = result match
    case Left(AocError.ParseError(_, message))   => Some(message)
    case Left(AocError.ValidationError(message)) => Some(message)
    case Left(AocError.FileReadError(_, _))      => None
    case Right(_)                                => None

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse - official example"):
      assertTrue(parse("sample", example).exists(schematic =>
        schematic.gridSize == 5 && schematic.rooms.keySet == Set('T', 't', '9', '2') &&
          schematic.rooms.get('T')
            .exists(room => room.recursive.headOption.flatMap(_.headOption).contains('9'))
      ))
    ,
    test("parse - minimal valid schematic"):
      assertTrue(
        parse("sample", minimal)
          .exists(schematic => schematic.gridSize == 3 && schematic.rooms.keySet == Set('T'))
      )
    ,
    test("parse - missing root room T"):
      val text = """Room "A":
                   |
                   |AAA
                   |AAA
                   |AAA
                   |
                   |#.#
                   |...
                   |#.#""".stripMargin
      assertTrue(
        errorMessage(parse("sample", text)).contains("schematic is missing the root room 'T'")
      )
    ,
    test("parse - unknown room reference"):
      val text = """Room "T":
                   |
                   |TTT
                   |TZT
                   |TTT
                   |
                   |#.#
                   |...
                   |#.#""".stripMargin
      assertTrue(
        errorMessage(parse("sample", text)).exists(_.contains("references unknown room 'Z'"))
      )
    ,
    test("parse - missing doorway opening"):
      val text = """Room "T":
                   |
                   |TTT
                   |TTT
                   |TTT
                   |
                   |###
                   |...
                   |#.#""".stripMargin
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("missing its Up doorway")))
    ,
    test("parse - duplicate room"):
      val text = """Room "T":
                   |
                   |TTT
                   |TTT
                   |TTT
                   |
                   |#.#
                   |...
                   |#.#
                   |
                   |
                   |Room "T":
                   |
                   |TTT
                   |TTT
                   |TTT
                   |
                   |#.#
                   |...
                   |#.#""".stripMargin
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("duplicate room 'T'")))
    ,
    test("parse - malformed header"):
      val text = """Room "T"
                   |
                   |TTT
                   |TTT
                   |TTT
                   |
                   |#.#
                   |...
                   |#.#""".stripMargin
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("expected Room")))
    ,
    test("parse - even diagram size"):
      val text = """Room "T":
                   |
                   |TT
                   |TT
                   |
                   |..
                   |..""".stripMargin
      assertTrue(errorMessage(parse("sample", text)).exists(_.contains("positive and odd")))
    ,
    test("initialRegion - example T connects all four doorways"):
      val region = parse("sample", example).fold(
        _ => None,
        schematic => schematic.rooms.get('T').map(room => initialRegion(room, schematic.gridSize)),
      )
      val distance = region
        .flatMap(_.distances.get(Port(Side.Left, 0L)).flatMap(_.get(Port(Side.Right, 0L))))
      assertTrue(region.exists(_.terminals.size == 4), distance == Some(6L))
    ,
    test("initialRegion - example 9 has no connected terminals"):
      val region = parse("sample", example).fold(
        _ => None,
        schematic => schematic.rooms.get('9').map(room => initialRegion(room, schematic.gridSize)),
      )
      assertTrue(region.exists(_.terminals.isEmpty))
    ,
    test("solveShortestPath - example with zero recursive expansions is 40"):
      assertTrue(
        parse("sample", example)
          .fold(_ => false, schematic => solveShortestPath(schematic, 0) == Right(40L))
      )
    ,
    test("solveShortestPath - example with one recursive expansion is 222"):
      assertTrue(
        parse("sample", example)
          .fold(_ => false, schematic => solveShortestPath(schematic, 1) == Right(222L))
      )
    ,
    test("solveShortestPath - negative expansions rejected"):
      assertTrue(parse("sample", example).fold(
        _ => false,
        schematic =>
          solveShortestPath(schematic, -1) ==
            Left(AocError.ValidationError("expansions must not be negative: -1")),
      ))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).flatMap(part1) == Right(19472200L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day12.txt")
        .map(schematic => assertTrue(schematic.rooms.size == 36, schematic.gridSize == 19))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day12-missing.txt").either.map { result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day12-missing.txt", _) => true
          case _                                                     => false
        })
      }
    ,
    test("part1 - real input"):
      readFile("inputs/Day12.txt")
        .map(schematic => assertTrue(part1(schematic) == Right(822133334854362L))),
  )
  end spec

end Day12Test
