package aoc2020.day24

import aoc2020.util.AocError
import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val example: String = """sesenwnenenewseeswwswswwnenewsewsw
                                  |neeenesenwnwwswnenewnwwsewnenwseswesw
                                  |seswneswswsenwwnwse
                                  |nwnwneseeswswnenewneswwnewseswneseene
                                  |swweswneswnenwsewnwneneseenw
                                  |eesenwseswswnenwswnwnwsewwnwsene
                                  |sewnenenenesenwsewnenwwwse
                                  |wenwwweseeeweswwwnwwe
                                  |wsweesenenewnwwnwsenewsenwwsesesenwne
                                  |neeswseenwwswnwswswnw
                                  |nenwswwsewswnenenewsenwsenwnesesenew
                                  |enewnwewneswsewnwswenweswnenwsenwsw
                                  |sweneswneswneneenwnewenewwneswswnese
                                  |swwesenesewenwneswnwwneseswwne
                                  |enesenwswwswneneswsenwnewswseenwsese
                                  |wnwnesenesenenwwnenwsewesewsesesew
                                  |nenewswnwewswnenesenwnesewesw
                                  |eneswnwswnwsenenwnwnwwseeswneewsenese
                                  |neswnwewnwnwseenwseesewsenwsweewe
                                  |wseweeenwnesenwwwswnew""".stripMargin

  private def destination(line: String): Option[Coordinate] = parse("test", line).toOption
    .flatMap(_.paths.headOption).map(_.foldLeft(Coordinate(0, 0))(move))

  def spec: Spec[Any, AocError] = suite("Day24")(
    test("parse reads all official example paths") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => input.paths.length == 20))
    },
    test("parse tokenizes one-letter and two-letter directions") {
      val parsed = parse("test", "eswnenw\nswse")
      val directions = parsed.toOption.map(_.paths)
      assertTrue(
        directions == Some(Seq(
          Seq(Direction.East, Direction.SouthWest, Direction.NorthEast, Direction.NorthWest),
          Seq(Direction.SouthWest, Direction.SouthEast),
        ))
      )
    },
    test("parse ignores surrounding whitespace and blank lines") {
      val parsed = parse("test", "\n  esew  \n\n  wse \n")
      assertTrue(parsed.toOption.exists(input => input.paths.length == 2))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects an unknown direction letter")(assertTrue(parse("test", "esx").isLeft)),
    test("parse rejects a trailing vertical letter")(assertTrue(parse("test", "esn").isLeft)),
    test("parse rejects a vertical letter followed by an invalid letter") {
      assertTrue(parse("test", "enx").isLeft)
    },
    test("destination of esew is adjacent to the reference tile") {
      assertTrue(destination("esew") == Some(Coordinate(0, -1)))
    },
    test("destination of nwwswee is the reference tile") {
      assertTrue(destination("nwwswee") == Some(Coordinate(0, 0)))
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 10))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day24.txt")
        result = part1(input)
      yield assertTrue(result == 269)
    },
    test("part2 matches the official example after 100 days") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 2208))
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day24.txt")
        result = part2(input)
      yield assertTrue(result == 3667)
    },
  )
  end spec

end Day24Test
