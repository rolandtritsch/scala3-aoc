package aoc2020.day22

import aoc2020.util.AocError
import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val example: String = """Player 1:
                                  |9
                                  |2
                                  |6
                                  |3
                                  |1
                                  |
                                  |Player 2:
                                  |5
                                  |8
                                  |4
                                  |7
                                  |10""".stripMargin

  def spec: Spec[Any, AocError] = suite("Day22")(
    test("parse reads both decks in order") {
      val parsed = parse("test", example)
      val decks = parsed.toOption
        .map(input => (input.player1.map(cardValue), input.player2.map(cardValue)))
      assertTrue(decks == Some((Seq(9, 2, 6, 3, 1), Seq(5, 8, 4, 7, 10))))
    },
    test("parse ignores surrounding whitespace and trailing newlines") {
      val parsed = parse("test", s"\n  $example  \n\n")
      assertTrue(parsed.toOption.exists(input => input.player1.length == 5))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects a missing player one header") {
      assertTrue(parse("test", "Player 2:\n5\n8").isLeft)
    },
    test("parse rejects a missing player two header") {
      assertTrue(parse("test", "Player 1:\n9\n2").isLeft)
    },
    test("parse rejects an empty deck")(assertTrue(
      parse("test", "Player 1:\n\nPlayer 2:\n5").isLeft
    )),
    test("parse rejects a non-numeric card") {
      assertTrue(parse("test", "Player 1:\nx\nPlayer 2:\n5").isLeft)
    },
    test("parse rejects a non-positive card") {
      assertTrue(parse("test", "Player 1:\n0\nPlayer 2:\n5").isLeft)
    },
    test("parse rejects duplicate card values") {
      assertTrue(parse("test", "Player 1:\n5\nPlayer 2:\n5").isLeft)
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 306L))
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 291L))
    },
    test("part2 ends a looping game as a win for player one") {
      val looping = """Player 1:
                      |43
                      |19
                      |
                      |Player 2:
                      |2
                      |29
                      |14""".stripMargin
      val parsed = parse("test", looping)
      assertTrue(parsed.toOption.exists(input => part2(input) == 105L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day22.txt")
        result = part1(input)
      yield assertTrue(result == 32489L)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day22.txt")
        result = part2(input)
      yield assertTrue(result == 35676L)
    },
  )
  end spec

end Day22Test
