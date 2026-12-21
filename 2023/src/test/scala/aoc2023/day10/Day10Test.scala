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
    test("real input: part1"):
      for
        maze <- readFile("inputs/Day10.txt")
        result = part1(maze)
      yield assertTrue(result == 6831),
  )
  end spec

end Day10Test
