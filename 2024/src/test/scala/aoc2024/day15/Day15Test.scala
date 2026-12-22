package aoc2024.day15

import aoc2024.util.AocError
import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val smallMap = """########
                           |#..O.O.#
                           |##@.O..#
                           |#...O..#
                           |#.#.O..#
                           |#...O..#
                           |#......#
                           |########""".stripMargin

  private val smallMoves = "<^^>>>vv<v>>v<<"

  private val largerMap = """##########
                            |#..O..O.O#
                            |#......O.#
                            |#.OO..O.O#
                            |#..O@..O.#
                            |#O#..O...#
                            |#O..O..O.#
                            |#.OO.O.OO#
                            |#....O...#
                            |##########""".stripMargin

  private val largerMoves =
    """<vv>^<v^>v>^vv^v>v<>v^v<v<^vv<<<^><<><>>v<vvv<>^v^>^<<<><<v<<<v^vv^v>^
      |vvv<<^>^v^^><<>>><>^<<><^vv^^<>vvv<>><^^v>^>vv<>v<<<<v<^v>^<^^>>>^<v<v
      |><>vv>v^v^<>><>>>><^^>vv>v<^^^>>v^v^<^^>v^^>v^<^v>v<>>v^v^<v>v^^<^^vv<
      |<<v<^>>^^^^>>>v^<>vvv^><v<<<>^^^vv^<vvv>^>v<^^^^v<>^>vvvv><>>v^<<^^^^^
      |^><^><>>><>^^<<^^v>>><^<v>^<vv>>v>>>^v><>^v><<<<v>>v<v<v>vvv>^<><<>^><
      |^>><>^v<><^vvv<^^<><v<<<<<><^v<<<><<<^^<v<^^^><^>>^<v^><<<^>>^v<v^v<v^
      |>^>>^v>vv>^<<^v<>><<><<v<<v><>v<^vv<<<>^^v^>^^>>><<^v>>v^v><^^>>^<>vv^
      |<><^^>^^^<><vvvvv^v<v<<>^v<v>v<<^><<><<><<<^^<<<^<<>><<><^^^>^^<>^>v<>
      |^^>vv<^v^v<vv>^<><v<^v>^^^>>>^^vvv^>vvv<>>>^<^>>>>>^<<^v>^vvv<>^<><<v>
      |v^^>>><<^^<>>^v^<v^vv<>v^<<>^<^v^v><^<<<><<^<v><v<>vv>>v><v^<vv<>v^<<^""".stripMargin

  private def puzzle(map: String, moves: String): String = s"$map\n\n$moves"

  def spec: Spec[Any, Any] = suite("Day15")(
    test("parse - small example"):
      val parsed = parse("sample", puzzle(smallMap, smallMoves))
      assertTrue(
        parsed.map(_.warehouse.width) == Right(8),
        parsed.map(_.warehouse.height) == Right(8),
        parsed.map(_.warehouse.robot) == Right(Position(2, 2)),
        parsed.map(_.warehouse.boxes.size) == Right(6),
        parsed.map(_.moves.size) == Right(15),
      )
    ,
    test("parse - larger example"):
      val parsed = parse("sample", puzzle(largerMap, largerMoves))
      assertTrue(
        parsed.map(_.warehouse.width) == Right(10),
        parsed.map(_.warehouse.height) == Right(10),
        parsed.map(_.warehouse.robot) == Right(Position(4, 4)),
        parsed.map(_.warehouse.boxes.size) == Right(21),
      )
    ,
    test("parse - moves split across lines are joined"):
      val wrapped = "########\n##@....#\n##...O.#\n########\n\n<^>\n>v<"
      assertTrue(
        parse("sample", wrapped).map(_.moves) == Right(Seq(
          Direction.Left,
          Direction.Up,
          Direction.Right,
          Direction.Right,
          Direction.Down,
          Direction.Left,
        ))
      )
    ,
    test("parse - trailing newline ignored"):
      val withNewline = puzzle(smallMap, smallMoves) + "\n"
      assertTrue(parse("sample", withNewline).map(part1) == Right(2028))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - empty map row"):
      assertTrue(
        parse("sample", "\n\n>") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - missing blank separator"):
      assertTrue(
        parse("sample", smallMap) ==
          Left(AocError.ParseError("sample", "expected a blank line between the map and the moves"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "###\n#@##\n\n>") ==
          Left(AocError.ParseError("sample", "line 2: row width 4 does not match 3"))
      )
    ,
    test("parse - invalid map character"):
      assertTrue(
        parse("sample", "###\n#x@\n\n>") ==
          Left(AocError.ParseError("sample", "line 2: invalid map character 'x' at column 2"))
      )
    ,
    test("parse - missing robot"):
      assertTrue(
        parse("sample", "###\n#.#\n\n>") ==
          Left(AocError.ParseError("sample", "expected a robot '@'"))
      )
    ,
    test("parse - duplicate robot"):
      assertTrue(
        parse("sample", "###\n@@#\n\n>") ==
          Left(AocError.ParseError("sample", "expected exactly one robot '@'"))
      )
    ,
    test("parse - invalid move character"):
      assertTrue(
        parse("sample", "###\n#@#\n\n>x") ==
          Left(AocError.ParseError("sample", "invalid move 'x' at move character 2"))
      )
    ,
    test("part1 - official small example"):
      assertTrue(parse("sample", puzzle(smallMap, smallMoves)).map(part1) == Right(2028))
    ,
    test("part1 - official larger example"):
      assertTrue(parse("sample", puzzle(largerMap, largerMoves)).map(part1) == Right(10092))
    ,
    test("part1 - pushing a box into a wall moves nothing"):
      assertTrue(parse("sample", "####\n#O@#\n####\n\n<").map(part1) == Right(101))
    ,
    test("part1 - pushes a box into free space"):
      assertTrue(parse("sample", "#####\n#@O.#\n#####\n\n>").map(part1) == Right(103))
    ,
    test("readFile - real input"):
      readFile("inputs/Day15.txt").map(puzzle =>
        assertTrue(
          puzzle.warehouse.width == 50,
          puzzle.warehouse.height == 50,
          puzzle.moves.size == 20000,
          part1(puzzle) == 1463512,
        )
      )
    ,
    test("widen - small example doubles every tile"):
      val widened = parse("sample", puzzle(smallMap, smallMoves)).map(p => widen(p.warehouse))
      assertTrue(
        widened.map(_.width) == Right(16),
        widened.map(_.height) == Right(8),
        widened.map(_.robot) == Right(Position(2, 4)),
        widened.map(_.boxes.size) == Right(6),
        widened.map(_.boxes.contains(Position(1, 6))) == Right(true),
        widened.map(_.boxes.contains(Position(2, 8))) == Right(true),
        widened.map(_.walls.contains(Position(2, 3))) == Right(true),
      )
    ,
    test("part2 - official wide example"):
      val wideExample = """#######
                          |#...#.#
                          |#.....#
                          |#..OO@#
                          |#..O..#
                          |#.....#
                          |#######""".stripMargin
      assertTrue(parse("sample", puzzle(wideExample, "<vv<<^^<<^^")).map(part2) == Right(618))
    ,
    test("part2 - official larger example"):
      assertTrue(parse("sample", puzzle(largerMap, largerMoves)).map(part2) == Right(9021))
    ,
    test("part2 - pushing a wide box into a wall vertically moves nothing"):
      val blocked = "#####\n#.O.#\n#.@.#\n#...#\n#####\n\n^"
      assertTrue(parse("sample", blocked).map(part2) == Right(104))
    ,
    test("part2 - vertical push shifts a whole stack of boxes"):
      val stack = "#######\n#.....#\n#..O..#\n#..O..#\n#..@..#\n#.....#\n#######\n\n^"
      assertTrue(parse("sample", stack).map(part2) == Right(312))
    ,
    test("part2 - horizontal push shifts a row of wide boxes"):
      val row = "##########\n#@OO.O...#\n#........#\n##########\n\n>>>"
      assertTrue(parse("sample", row).map(part2) == Right(106 + 108 + 110))
    ,
    test("part2 - real input"):
      readFile("inputs/Day15.txt").map(puzzle => assertTrue(part2(puzzle) == 1486520))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day15-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day15-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day15Test
