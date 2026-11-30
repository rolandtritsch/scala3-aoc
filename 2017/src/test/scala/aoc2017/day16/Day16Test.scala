package aoc2017.day16

import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val exampleInput: String = "s1,x3/4,pe/b"

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse example input"):
      val moves = parse("test", exampleInput).toOption.get
      assertTrue(moves == Seq(Move.Spin(1), Move.Exchange(3, 4), Move.Partner('e', 'b')))
    ,
    test("part1 example (five programs)"):
      val moves = parse("test", exampleInput).toOption.get
      assertTrue(dance(moves, 5) == "baedc")
    ,
    test("part1 real input"):
      for input <- readFile("inputs/Day16.txt") yield assertTrue(part1(input) == "bijankplfgmeodhc")
    ,
    test("part2 example (two dances)"):
      val moves = parse("test", exampleInput).toOption.get
      assertTrue(danceTimes(moves, 5, 2) == "ceadb")
    ,
    test("part2 real input"):
      for input <- readFile("inputs/Day16.txt") yield assertTrue(part2(input) == "bpjahknliomefdgc"),
  )
  end spec

end Day16Test
