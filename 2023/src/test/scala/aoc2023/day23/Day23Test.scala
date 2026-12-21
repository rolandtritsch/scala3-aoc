package aoc2023.day23

import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example: String = """#.#####################
                                  |#.......#########...###
                                  |#######.#########.#.###
                                  |###.....#.>.>.###.#.###
                                  |###v#####.#v#.###.#.###
                                  |###.>...#.#.#.....#...#
                                  |###v###.#.#.#########.#
                                  |###...#.#.#.......#...#
                                  |#####.#.#.#######.#.###
                                  |#.....#.#.#.......#...#
                                  |#.#####.#.#.#########v#
                                  |#.#...#...#...###...>.#
                                  |#.#.#v#######v###.###v#
                                  |#...#.>.#...>.>.#.###.#
                                  |#####v#.#.###v#.#.###.#
                                  |#.....#...#...#.#.#...#
                                  |#.#########.###.#.#.###
                                  |#...###...#...#...#.###
                                  |###.###.#.###v#####v###
                                  |#...#...#.#.>.>.#.>.###
                                  |#.###.###.#.###.#.#v###
                                  |#.....###...###...#...#
                                  |#####################.#""".stripMargin

  private def parsed(input: String): Option[TrailMap] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(map =>
        map.rows == 23 && map.columns == 23 && map.start == Position(0, 1) &&
          map.goal == Position(22, 21) && tileAt(map, Position(0, 0)) == Some(Tile.Wall) &&
          tileAt(map, Position(0, 1)) == Some(Tile.Path) &&
          tileAt(map, Position(3, 10)) == Some(Tile.Slope(Direction.Right)) &&
          tileAt(map, Position(4, 3)) == Some(Tile.Slope(Direction.Down)) &&
          tileAt(map, Position(3, 6)) == Some(Tile.Path)
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "#.#\n#.#\n##").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\n#.#").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", "#.#\n#X#\n#.#").isLeft)
    ,
    test("parse rejects a missing start"):
      assertTrue(parse("test", "###\n#.#\n#.#").isLeft)
    ,
    test("parse rejects several starts"):
      assertTrue(parse("test", ".#.\n#.#\n#.#").isLeft)
    ,
    test("parse rejects a slope in the start row"):
      assertTrue(parse("test", "#v#\n#.#\n#.#").isLeft)
    ,
    test("parse rejects a missing goal"):
      assertTrue(parse("test", "#.#\n#.#\n###").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(94))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2) == Some(154))
    ,
    test("real input: part1"):
      for
        trailMap <- readFile("inputs/Day23.txt")
        result = part1(trailMap)
      yield assertTrue(result == Some(2362))
    ,
    test("real input: part2"):
      for
        trailMap <- readFile("inputs/Day23.txt")
        result = part2(trailMap)
      yield assertTrue(result == Some(6538)),
  )
  end spec

end Day23Test
