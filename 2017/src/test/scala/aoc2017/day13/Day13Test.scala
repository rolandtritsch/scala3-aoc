package aoc2017.day13

import zio.Scope
import zio.test.*
import zio.test.Assertion.*

object Day13Test extends ZIOSpecDefault:

  val exampleInput: String = """0: 3
                               |1: 2
                               |4: 4
                               |6: 4""".stripMargin

  def spec: Spec[TestEnvironment & Scope, Any] = suite("Day13")(
    test("parse example input") {
      val result = parse("test", exampleInput)
      assert(result)(isRight(
        equalTo(Input(Map(0 -> Layer(0, 3), 1 -> Layer(1, 2), 4 -> Layer(4, 4), 6 -> Layer(6, 4))))
      ))
    },
    test("part1 example") {
      val input = parse("test", exampleInput).toOption.get
      assert(part1(input))(equalTo(24))
    },
    test("part1 real input") {
      for input <- readFile("inputs/Day13.txt") yield assert(part1(input))(equalTo(1632))
    },
    test("part2 example") {
      val input = parse("test", exampleInput).toOption.get
      assert(part2(input))(equalTo(10L))
    },
    test("part2 real input") {
      for input <- readFile("inputs/Day13.txt") yield assert(part2(input))(equalTo(3834136L))
    },
  )
  end spec

end Day13Test
