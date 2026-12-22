package aoc2023.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val example: String = """O....#....
                                  |O.OO#....#
                                  |.....##...
                                  |OO.#O....O
                                  |.O.....O#.
                                  |O.#..O.#.#
                                  |..O..#O..O
                                  |.......O..
                                  |#....###..
                                  |#OO..#....""".stripMargin

  private def parsed(input: String): Option[Platform] = parse("test", input).toOption

  private def render(platform: Platform): Seq[String] = platform.rows.map(_.map {
    case Cell.Empty   => '.'
    case Cell.Rounded => 'O'
    case Cell.Cube    => '#'
  }.mkString)

  def spec: Spec[Any, Any] = suite("Day14")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(platform =>
        height(platform) == 10 && platform.rows.map(_.length).forall(_ == 10) &&
          platform.rows.head.take(3) == Seq(Cell.Rounded, Cell.Empty, Cell.Empty) &&
          platform.rows(1)(4) == Cell.Cube && platform.rows(9)(0) == Cell.Cube &&
          platform.rows(9)(5) == Cell.Cube && platform.rows(9)(9) == Cell.Empty
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", ".O.\n.O").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\n.O.").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", ".O.\n.X.\n.O.").isLeft)
    ,
    test("tiltColumn rolls rounded rocks north past empty cells but stops at cubes"):
      assertTrue(
        tiltColumn(
          Seq(Cell.Empty, Cell.Rounded, Cell.Empty, Cell.Cube, Cell.Rounded, Cell.Empty)
        ) == Seq(Cell.Rounded, Cell.Empty, Cell.Empty, Cell.Cube, Cell.Rounded, Cell.Empty)
      )
    ,
    test("tiltNorth matches the official example"):
      assertTrue(parsed(example).map(tiltNorth).exists(platform =>
        platform.rows.map(_.map {
          case Cell.Empty   => '.'
          case Cell.Rounded => 'O'
          case Cell.Cube    => '#'
        }.mkString) == Seq(
          "OOOO.#.O..",
          "OO..#....#",
          "OO..O##..O",
          "O..#.OO...",
          "........#.",
          "..#....#.#",
          "..O..#.O.O",
          "..O.......",
          "#....###..",
          "#....#....",
        )
      ))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(136))
    ,
    test("spinCycle matches the official example after 1, 2, and 3 cycles"):
      val afterEachCycle = parsed(example).map(platform =>
        (1 to 3).scanLeft(platform)((current, _) => spinCycle(current)).tail.map(render)
      )
      assertTrue(
        afterEachCycle == Some(Seq(
          Seq(
            ".....#....",
            "....#...O#",
            "...OO##...",
            ".OO#......",
            ".....OOO#.",
            ".O#...O#.#",
            "....O#....",
            "......OOOO",
            "#...O###..",
            "#..OO#....",
          ),
          Seq(
            ".....#....",
            "....#...O#",
            ".....##...",
            "..O#......",
            ".....OOO#.",
            ".O#...O#.#",
            "....O#...O",
            ".......OOO",
            "#..OO###..",
            "#.OOO#...O",
          ),
          Seq(
            ".....#....",
            "....#...O#",
            ".....##...",
            "..O#......",
            ".....OOO#.",
            ".O#...O#.#",
            "....O#...O",
            ".......OOO",
            "#...O###.O",
            "#.OOO#...O",
          ),
        ))
      )
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(64))
    ,
    test("real input: part1"):
      for
        platform <- readFile("inputs/Day14.txt")
        result = part1(platform)
      yield assertTrue(result == 109654)
    ,
    test("real input: part2"):
      for
        platform <- readFile("inputs/Day14.txt")
        result = part2(platform)
      yield assertTrue(result == 94876),
  )
  end spec

end Day14Test
