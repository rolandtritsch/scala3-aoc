package aoc2023.day02

import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example: String = """Game 1: 3 blue, 4 red; 1 red, 2 green, 6 blue; 2 green
Game 2: 1 blue, 2 green; 3 green, 4 blue, 1 red; 1 green, 1 blue
Game 3: 8 green, 6 blue, 20 red; 5 blue, 4 red, 13 green; 5 green, 1 red
Game 4: 1 green, 3 red, 6 blue; 3 green, 6 red; 3 green, 15 blue, 14 red
Game 5: 6 red, 1 blue, 3 green; 2 blue, 1 red, 2 green"""

  private def parsed(input: String): Option[Seq[Game]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(games =>
        games.map(game => (game.id, game.reveals.length)) ==
          Seq(1 -> 3, 2 -> 3, 3 -> 3, 4 -> 3, 5 -> 2)
      ))
    ,
    test("parse reads an example game's reveals"):
      assertTrue(
        parsed(example).map(_.head) ==
          Some(Game(1, Seq(Reveal(4, 0, 3), Reveal(1, 2, 6), Reveal(0, 2, 0))))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without a colon"):
      assertTrue(parse("test", "Game 1 3 blue").isLeft)
    ,
    test("parse rejects a non-sequential game number"):
      assertTrue(parse("test", "Game 2: 3 blue").isLeft)
    ,
    test("parse rejects a malformed header"):
      assertTrue(parse("test", "Round 1: 3 blue").isLeft)
    ,
    test("parse rejects an invalid game number"):
      assertTrue(parse("test", "Game x: 3 blue").isLeft)
    ,
    test("parse rejects an empty reveal"):
      assertTrue(parse("test", "Game 1: 3 blue; ").isLeft)
    ,
    test("parse rejects an empty entry"):
      assertTrue(parse("test", "Game 1: 3 blue, ").isLeft)
    ,
    test("parse rejects an invalid cube entry"):
      assertTrue(parse("test", "Game 1: 3").isLeft)
    ,
    test("parse rejects an unknown color"):
      assertTrue(parse("test", "Game 1: 3 yellow").isLeft)
    ,
    test("parse rejects a non-numeric count"):
      assertTrue(parse("test", "Game 1: x blue").isLeft)
    ,
    test("parse rejects a negative count"):
      assertTrue(parse("test", "Game 1: -3 blue").isLeft)
    ,
    test("parse rejects a repeated color"):
      assertTrue(parse("test", "Game 1: 3 blue, 4 blue").isLeft)
    ,
    test("isPossible matches the official example"):
      assertTrue(parsed(example).exists(
        _.map(game => game.id -> isPossible(game, Reveal(12, 13, 14))) ==
          Seq(1 -> true, 2 -> true, 3 -> false, 4 -> false, 5 -> true)
      ))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(8L))
    ,
    test("minimumSupply matches the official example"):
      assertTrue(parsed(example).exists(
        _.map(minimumSupply) == Seq(
          Reveal(4, 2, 6),
          Reveal(1, 3, 4),
          Reveal(20, 13, 6),
          Reveal(14, 3, 15),
          Reveal(6, 3, 2),
        )
      ))
    ,
    test("power matches the official example"):
      assertTrue(
        power(Reveal(4, 2, 6)) == 48L && power(Reveal(1, 3, 4)) == 12L &&
          power(Reveal(20, 13, 6)) == 1560L && power(Reveal(14, 3, 15)) == 630L &&
          power(Reveal(6, 3, 2)) == 36L
      )
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(2286L))
    ,
    test("real input: part1"):
      for
        games <- readFile("inputs/Day02.txt")
        result = part1(games)
      yield assertTrue(result == 2085L)
    ,
    test("real input: part2"):
      for
        games <- readFile("inputs/Day02.txt")
        result = part2(games)
      yield assertTrue(result == 79315L),
  )
  end spec

end Day02Test
