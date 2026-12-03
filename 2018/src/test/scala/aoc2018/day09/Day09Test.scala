package aoc2018.day09

import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private def game(players: Int, lastMarble: Int): String =
    s"$players players; last marble is worth $lastMarble points"

  private def scoreOf(players: Int, lastMarble: Int): Long =
    parse("sample", game(players, lastMarble)).fold(_ => -1L, part1)

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse - rejects malformed descriptions"):
      assertTrue(
        Seq(
          "not a game",
          "players; last marble is worth 25 points",
          "9 players; last marble is worth points",
          "0 players; last marble is worth 25 points",
          "9 players; last marble is worth -1 points",
          "9 players; last marble is worth 25",
          "9 players, last marble is worth 25 points",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - short example"):
      assertTrue(scoreOf(9, 25) == 32L)
    ,
    test("part1 - further examples"):
      assertTrue(
        scoreOf(10, 1618) == 8317L && scoreOf(13, 7999) == 146373L && scoreOf(17, 1104) == 2764L &&
          scoreOf(21, 6111) == 54718L && scoreOf(30, 5807) == 37305L
      )
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day09.txt").map(g => assertTrue(part1(g) == 404611L))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day09.txt").map(g => assertTrue(part2(g) == 3350093681L)),
  )
  end spec

end Day09Test
