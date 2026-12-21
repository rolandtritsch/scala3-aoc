package aoc2023.day16

import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val example: String = """.|...\....
                                  ||.-.\.....
                                  |.....|-...
                                  |........|.
                                  |..........
                                  |.........\
                                  |..../.\\..
                                  |.-.-/..|..
                                  |.|....-|.\
                                  |..//.|....""".stripMargin

  private def parsed(input: String): Option[Contraption] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(contraption =>
        contraption.rows == 10 && contraption.columns == 10 &&
          tileAt(contraption, Position(0, 0)) == Some(Tile.Empty) &&
          tileAt(contraption, Position(0, 1)) == Some(Tile.VerticalSplitter) &&
          tileAt(contraption, Position(0, 5)) == Some(Tile.MirrorBackslash) &&
          tileAt(contraption, Position(1, 0)) == Some(Tile.VerticalSplitter) &&
          tileAt(contraption, Position(1, 2)) == Some(Tile.HorizontalSplitter) &&
          tileAt(contraption, Position(1, 4)) == Some(Tile.MirrorBackslash) &&
          tileAt(contraption, Position(2, 5)) == Some(Tile.VerticalSplitter) &&
          tileAt(contraption, Position(2, 6)) == Some(Tile.HorizontalSplitter)
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", ".-.\n.-").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\n.-.").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", ".-.\n.X.\n.-.").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(46))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(51))
    ,
    test("real input: part1"):
      for
        contraption <- readFile("inputs/Day16.txt")
        result = part1(contraption)
      yield assertTrue(result == 6902)
    ,
    test("real input: part2"):
      for
        contraption <- readFile("inputs/Day16.txt")
        result = part2(contraption)
      yield assertTrue(result == 7697),
  )
  end spec

end Day16Test
