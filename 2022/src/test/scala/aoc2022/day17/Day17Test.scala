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
      for input <- readFile("inputs/Day17.txt") yield assertTrue(part1(input) == 3059),
  )
  end spec

end Day17Test
