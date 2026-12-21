package aoc2022.day17

import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val example = ">>><<><>><<<>><>>><<<>>><<<><<<>><>><<>>"

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day17")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(_.jets.size == 40))
    ,
    test("parse translates pushes"):
      assertTrue(parsed("<>").exists(_.jets == Seq(Jet.PushLeft, Jet.PushRight)))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects whitespace-only input")(assertTrue(parse("test", " \n").isLeft)),
    test("parse rejects an invalid jet")(assertTrue(parse("test", "<x>").isLeft)),
    test("heightAfter matches the official example"):
      assertTrue(parsed(example).map(input => heightAfter(input.jets, 2022)) == Some(3068))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(3068))
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day17.txt") yield assertTrue(part1(input) == 3059)
    ,
    test("heightAfterRocks matches direct simulation on the example"):
      assertTrue(parsed(example).exists(input =>
        heightAfterRocks(input.jets, 5000L) == heightAfter(input.jets, 5000).toLong
      ))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(1514285714288L))
    ,
    test("heightAfterRocks matches direct simulation on the real input"):
      for input <- readFile("inputs/Day17.txt")
      yield assertTrue(heightAfterRocks(input.jets, 5000L) == heightAfter(input.jets, 5000).toLong)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day17.txt") yield assertTrue(part2(input) == 1500874635587L),
  )
  end spec

end Day17Test
