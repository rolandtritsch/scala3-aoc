package aoc2023.day10

import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val squareLoop: String = """.....
                                     |.S-7.
                                     |.|.|.
                                     |.L-J.
                                     |.....""".stripMargin

  private val messySquareLoop: String = """-L|F7
                                          |7S-7|
                                          |L|7||
                                          |-L-J|
                                          |L|-JF""".stripMargin

  private val complexLoop: String = """..F7.
                                      |.FJ|.
                                      |SJ.L7
                                      ||F--J
                                      |LJ...""".stripMargin

  private def grid(rows: String*): String = rows.mkString("\n")

  private val enclosedFour: String = grid(
    "...........",
    ".S-------7.",
    ".|F-----7|.",
    ".||.....||.",
    ".||.....||.",
    ".|L-7.F-J|.",
    ".|..|.|..|.",
    ".L--J.L--J.",
    "...........",
  )

  private val squeezingEnclosedFour: String = grid(
    "..........",
    ".S------7.",
    ".|F----7|.",
    ".||....||.",
    ".||....||.",
    ".|L-7F-J|.",
    ".|..||..|.",
    ".L--JL--J.",
    "..........",
  )

  private val enclosedEight: String = grid(
    ".F----7F7F7F7F-7....",
    ".|F--7||||||||FJ....",
    ".||.FJ||||||||L7....",
    "FJL7L7LJLJ||LJ.L-7..",
    "L--J.L7...LJS7F-7L7.",
    "....F-J..F7FJ|L7L7L7",
    "....L7.F7||L7|.L7L7|",
    ".....|FJLJ|FJ|F7|.LJ",
    "....FJL-7.||.||||...",
    "....L---J.LJ.LJLJ...",
  )

  private val enclosedTen: String = grid(
    "FF7FSF7F7F7F7F7F---7",
    "L|LJ||||||||||||F--J",
    "FL-7LJLJ||||||LJL-77",
    "F--JF--7||LJLJ7F7FJ-",
    "L---JF-JLJ.||-FJLJJ7",
    "|F|F-JF---7F7-L7L|7|",
    "|FFJF7L7F-JF7|JL---7",
    "7-L-JL7||F7|L7F-7F7|",
    "L.L7LFJ|||||FJL7||LJ",
    "L7JLJL-JLJLJL--JLJ.L",
  )

  private def parsed(input: String): Option[Maze] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse reads the official example"):
      assertTrue(parsed(squareLoop).exists { maze =>
        maze.rows == 5 && maze.columns == 5 && tileAt(maze, Position(1, 1)) == Some(Pipe.Start) &&
        tileAt(maze, Position(1, 2)) == Some(Pipe.Horizontal) &&
        tileAt(maze, Position(1, 3)) == Some(Pipe.SouthWest) &&
        tileAt(maze, Position(2, 1)) == Some(Pipe.Vertical) &&
        tileAt(maze, Position(3, 1)) == Some(Pipe.NorthEast) &&
        tileAt(maze, Position(3, 2)) == Some(Pipe.Horizontal) &&
        tileAt(maze, Position(3, 3)) == Some(Pipe.NorthWest) && maze.loop.size == 8 &&
        maze.loop.head == Position(1, 1)
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$squareLoop\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows")(assertTrue(parse("test", ".S.\n.-").isLeft)),
    test("parse rejects an empty row")(assertTrue(parse("test", "\n.S.").isLeft)),
    test("parse rejects an invalid character")(assertTrue(parse("test", ".S.\n.-X").isLeft)),
    test("parse rejects a maze with no start tile"):
      assertTrue(parse("test", ".-.\n.-.").isLeft)
    ,
    test("parse rejects a maze with two start tiles"):
      assertTrue(parse("test", ".S.\n.S.").isLeft)
    ,
    test("parse rejects a start tile not connected to two pipes"):
      assertTrue(parse("test", "....\n.S-.\n....").isLeft)
    ,
    test("part1 matches the official square example"):
      assertTrue(parsed(squareLoop).map(part1) == Some(4))
    ,
    test("part1 matches the official messy square example"):
      assertTrue(parsed(messySquareLoop).map(part1) == Some(4))
    ,
    test("part1 matches the official complex example"):
      assertTrue(parsed(complexLoop).map(part1) == Some(8))
    ,
    test("part1 returns 0 for an empty loop"):
      assertTrue(part1(Maze(0, 0, Map.empty, Seq.empty)) == 0)
    ,
    test("part2 matches the official four-tile example"):
      assertTrue(parsed(enclosedFour).map(part2) == Some(4))
    ,
    test("part2 matches the official squeezing example"):
      assertTrue(parsed(squeezingEnclosedFour).map(part2) == Some(4))
    ,
    test("part2 matches the official eight-tile example"):
      assertTrue(parsed(enclosedEight).map(part2) == Some(8))
    ,
    test("part2 matches the official ten-tile junk example"):
      assertTrue(parsed(enclosedTen).map(part2) == Some(10))
    ,
    test("part2 returns 0 for an empty loop"):
      assertTrue(part2(Maze(0, 0, Map.empty, Seq.empty)) == 0)
    ,
    test("real input: part1"):
      for
        maze <- readFile("inputs/Day10.txt")
        result = part1(maze)
      yield assertTrue(result == 6831)
    ,
    test("real input: part2"):
      for
        maze <- readFile("inputs/Day10.txt")
        result = part2(maze)
      yield assertTrue(result == 305),
  )
  end spec

end Day10Test
