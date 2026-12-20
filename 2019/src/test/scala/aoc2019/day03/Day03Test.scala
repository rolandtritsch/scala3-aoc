package aoc2019.day03

import aoc2019.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day03")(
    test("part1 example 1: R8,U5,L5,D3 and U7,R6,D4,L4") {
      val input = Input(
        WirePath(Seq(
          Move(Direction.R, 8),
          Move(Direction.U, 5),
          Move(Direction.L, 5),
          Move(Direction.D, 3),
        )),
        WirePath(Seq(
          Move(Direction.U, 7),
          Move(Direction.R, 6),
          Move(Direction.D, 4),
          Move(Direction.L, 4),
        )),
      )
      assertTrue(part1(input) == 6)
    },
    test(
      "part1 example 2: R75,D30,R83,U83,L12,D49,R71,U7,L72 and U62,R66,U55,R34,D71,R55,D58,R83"
    ) {
      val wireA = WirePath(Seq(
        Move(Direction.R, 75),
        Move(Direction.D, 30),
        Move(Direction.R, 83),
        Move(Direction.U, 83),
        Move(Direction.L, 12),
        Move(Direction.D, 49),
        Move(Direction.R, 71),
        Move(Direction.U, 7),
        Move(Direction.L, 72),
      ))
      val wireB = WirePath(Seq(
        Move(Direction.U, 62),
        Move(Direction.R, 66),
        Move(Direction.U, 55),
        Move(Direction.R, 34),
        Move(Direction.D, 71),
        Move(Direction.R, 55),
        Move(Direction.D, 58),
        Move(Direction.R, 83),
      ))
      assertTrue(part1(Input(wireA, wireB)) == 159)
    },
    test(
      "part1 example 3: R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51 and U98,R91,D20,R16,D67,R40,U7,R15,U6,R7"
    ) {
      val wireA = WirePath(Seq(
        Move(Direction.R, 98),
        Move(Direction.U, 47),
        Move(Direction.R, 26),
        Move(Direction.D, 63),
        Move(Direction.R, 33),
        Move(Direction.U, 87),
        Move(Direction.L, 62),
        Move(Direction.D, 20),
        Move(Direction.R, 33),
        Move(Direction.U, 53),
        Move(Direction.R, 51),
      ))
      val wireB = WirePath(Seq(
        Move(Direction.U, 98),
        Move(Direction.R, 91),
        Move(Direction.D, 20),
        Move(Direction.R, 16),
        Move(Direction.D, 67),
        Move(Direction.R, 40),
        Move(Direction.U, 7),
        Move(Direction.R, 15),
        Move(Direction.U, 6),
        Move(Direction.R, 7),
      ))
      assertTrue(part1(Input(wireA, wireB)) == 135)
    },
    test("part2 example 1: R8,U5,L5,D3 and U7,R6,D4,L4") {
      val input = Input(
        WirePath(Seq(
          Move(Direction.R, 8),
          Move(Direction.U, 5),
          Move(Direction.L, 5),
          Move(Direction.D, 3),
        )),
        WirePath(Seq(
          Move(Direction.U, 7),
          Move(Direction.R, 6),
          Move(Direction.D, 4),
          Move(Direction.L, 4),
        )),
      )
      assertTrue(part2(input) == 30)
    },
    test(
      "part2 example 2: R75,D30,R83,U83,L12,D49,R71,U7,L72 and U62,R66,U55,R34,D71,R55,D58,R83"
    ) {
      val wireA = WirePath(Seq(
        Move(Direction.R, 75),
        Move(Direction.D, 30),
        Move(Direction.R, 83),
        Move(Direction.U, 83),
        Move(Direction.L, 12),
        Move(Direction.D, 49),
        Move(Direction.R, 71),
        Move(Direction.U, 7),
        Move(Direction.L, 72),
      ))
      val wireB = WirePath(Seq(
        Move(Direction.U, 62),
        Move(Direction.R, 66),
        Move(Direction.U, 55),
        Move(Direction.R, 34),
        Move(Direction.D, 71),
        Move(Direction.R, 55),
        Move(Direction.D, 58),
        Move(Direction.R, 83),
      ))
      assertTrue(part2(Input(wireA, wireB)) == 610)
    },
    test(
      "part2 example 3: R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51 and U98,R91,D20,R16,D67,R40,U7,R15,U6,R7"
    ) {
      val wireA = WirePath(Seq(
        Move(Direction.R, 98),
        Move(Direction.U, 47),
        Move(Direction.R, 26),
        Move(Direction.D, 63),
        Move(Direction.R, 33),
        Move(Direction.U, 87),
        Move(Direction.L, 62),
        Move(Direction.D, 20),
        Move(Direction.R, 33),
        Move(Direction.U, 53),
        Move(Direction.R, 51),
      ))
      val wireB = WirePath(Seq(
        Move(Direction.U, 98),
        Move(Direction.R, 91),
        Move(Direction.D, 20),
        Move(Direction.R, 16),
        Move(Direction.D, 67),
        Move(Direction.R, 40),
        Move(Direction.U, 7),
        Move(Direction.R, 15),
        Move(Direction.U, 6),
        Move(Direction.R, 7),
      ))
      assertTrue(part2(Input(wireA, wireB)) == 410)
    },
    test("parse single line") {
      val input = "R8,U5,L5,D3\nU7,R6,D4,L4"
      assertTrue(
        parse("test", input) == Right(Input(
          WirePath(Seq(
            Move(Direction.R, 8),
            Move(Direction.U, 5),
            Move(Direction.L, 5),
            Move(Direction.D, 3),
          )),
          WirePath(Seq(
            Move(Direction.U, 7),
            Move(Direction.R, 6),
            Move(Direction.D, 4),
            Move(Direction.L, 4),
          )),
        ))
      )
    },
    test("parse rejects empty line") {
      val input = "\nU7,R6,D4,L4"
      assertTrue(parse("test", input).isLeft)
    },
    test("parse rejects unknown direction") {
      val input = "X8,U5\nU7,R6"
      assertTrue(parse("test", input).isLeft)
    },
    test("parse rejects non-numeric distance") {
      val input = "R8,U5\nU7,Rx"
      assertTrue(parse("test", input).isLeft)
    },
  )

  end spec

end Day03Test
