package aoc2022.day09

import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example = """R 4
                          |U 4
                          |L 3
                          |D 1
                          |R 4
                          |D 1
                          |L 5
                          |R 2""".stripMargin

  private val largerExample = """R 5
                                |U 8
                                |L 8
                                |D 3
                                |R 17
                                |D 10
                                |L 25
                                |U 20""".stripMargin

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse reads the official example motions"):
      assertTrue(parse("test", example).toOption.exists(
        _.motions == Seq(
          Motion(Direction.Right, 4),
          Motion(Direction.Up, 4),
          Motion(Direction.Left, 3),
          Motion(Direction.Down, 1),
          Motion(Direction.Right, 4),
          Motion(Direction.Down, 1),
          Motion(Direction.Left, 5),
          Motion(Direction.Right, 2),
        )
      ))
    ,
    test("parse accepts surrounding whitespace and extra spacing"):
      assertTrue(parse("test", "  R   4 \n\n U 2\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an unknown direction")(assertTrue(parse("test", "X 3").isLeft)),
    test("parse rejects a multi-character direction")(assertTrue(parse("test", "RR 3").isLeft)),
    test("parse rejects a zero step count")(assertTrue(parse("test", "R 0").isLeft)),
    test("parse rejects a non-numeric step count")(assertTrue(parse("test", "R x").isLeft)),
    test("parse rejects a missing step count")(assertTrue(parse("test", "R").isLeft)),
    test("parse rejects extra tokens")(assertTrue(parse("test", "R 3 4").isLeft)),
    test("follow leaves a touching tail in place"):
      assertTrue(
        follow(Position(1, 0), Position(0, 0)) == Position(0, 0),
        follow(Position(1, 1), Position(0, 0)) == Position(0, 0),
        follow(Position(0, 0), Position(0, 0)) == Position(0, 0),
      )
    ,
    test("follow pulls a collinear tail one step"):
      assertTrue(
        follow(Position(2, 0), Position(0, 0)) == Position(1, 0),
        follow(Position(0, 2), Position(0, 0)) == Position(0, 1),
      )
    ,
    test("follow pulls a diagonal tail diagonally"):
      assertTrue(
        follow(Position(2, 1), Position(0, 0)) == Position(1, 1),
        follow(Position(1, 2), Position(0, 0)) == Position(1, 1),
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 13))
    ,
    test("part2 matches the larger official example"):
      assertTrue(parse("test", largerExample).toOption.exists(input => part2(input) == 36))
    ,
    test("part2 tail on the smaller example barely moves"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 1))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day09.txt")
        result = part1(input)
      yield assertTrue(result == 6376)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day09.txt")
        result = part2(input)
      yield assertTrue(result == 2607),
  )
  end spec

end Day09Test
