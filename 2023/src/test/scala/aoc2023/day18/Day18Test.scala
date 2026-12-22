package aoc2023.day18

import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val example: String = """R 6 (#70c710)
                                  |D 5 (#0dc571)
                                  |L 2 (#5713f0)
                                  |D 2 (#d2c081)
                                  |R 2 (#59c680)
                                  |D 2 (#411b91)
                                  |L 5 (#8ceee2)
                                  |U 2 (#caa173)
                                  |L 1 (#1b58a2)
                                  |U 2 (#caa171)
                                  |R 2 (#7807d2)
                                  |U 3 (#a77fa3)
                                  |L 2 (#015232)
                                  |U 2 (#7a21e3)""".stripMargin

  private def parsed(input: String): Option[Seq[Step]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(steps =>
        steps.length == 14 && steps.map(step => (step.direction, step.distance)) == Seq(
          (Direction.Right, 6L),
          (Direction.Down, 5L),
          (Direction.Left, 2L),
          (Direction.Down, 2L),
          (Direction.Right, 2L),
          (Direction.Down, 2L),
          (Direction.Left, 5L),
          (Direction.Up, 2L),
          (Direction.Left, 1L),
          (Direction.Up, 2L),
          (Direction.Right, 2L),
          (Direction.Up, 3L),
          (Direction.Left, 2L),
          (Direction.Up, 2L),
        ) && steps.map(_.color.digits) == Seq(
          "70c710",
          "0dc571",
          "5713f0",
          "d2c081",
          "59c680",
          "411b91",
          "8ceee2",
          "caa173",
          "1b58a2",
          "caa171",
          "7807d2",
          "a77fa3",
          "015232",
          "7a21e3",
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line with too few fields"):
      assertTrue(parse("test", "R 6").isLeft)
    ,
    test("parse rejects a line with too many fields"):
      assertTrue(parse("test", "R 6 (#70c710) extra").isLeft)
    ,
    test("parse rejects an unknown direction"):
      assertTrue(parse("test", "X 6 (#70c710)").isLeft)
    ,
    test("parse rejects a zero distance"):
      assertTrue(parse("test", "R 0 (#70c710)").isLeft)
    ,
    test("parse rejects a non-numeric distance"):
      assertTrue(parse("test", "R six (#70c710)").isLeft)
    ,
    test("parse rejects a colour without parentheses"):
      assertTrue(parse("test", "R 6 #70c710").isLeft)
    ,
    test("parse rejects a colour that is not six hex digits"):
      assertTrue(parse("test", "R 6 (#70c71)").isLeft)
    ,
    test("parse rejects an empty line"):
      assertTrue(parse("test", "R 6 (#70c710)\n\nU 2 (#7a21e3)").isLeft)
    ,
    test("parse decodes each colour into its part2 dig"):
      assertTrue(parsed(example).exists(
        _.map(_.encoded) == Seq(
          Dig(Direction.Right, 461937L),
          Dig(Direction.Down, 56407L),
          Dig(Direction.Right, 356671L),
          Dig(Direction.Down, 863240L),
          Dig(Direction.Right, 367720L),
          Dig(Direction.Down, 266681L),
          Dig(Direction.Left, 577262L),
          Dig(Direction.Up, 829975L),
          Dig(Direction.Left, 112010L),
          Dig(Direction.Down, 829975L),
          Dig(Direction.Left, 491645L),
          Dig(Direction.Up, 686074L),
          Dig(Direction.Left, 5411L),
          Dig(Direction.Up, 500254L),
        )
      ))
    ,
    test("parse rejects a colour whose last hex digit is not a direction"):
      assertTrue(parse("test", "R 6 (#70c71f)").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(62L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(952408144115L))
    ,
    test("real input: part1"):
      for
        steps <- readFile("inputs/Day18.txt")
        result = part1(steps)
      yield assertTrue(result == 62365L)
    ,
    test("real input: part2"):
      for
        steps <- readFile("inputs/Day18.txt")
        result = part2(steps)
      yield assertTrue(result == 159485361249806L),
  )
  end spec

end Day18Test
