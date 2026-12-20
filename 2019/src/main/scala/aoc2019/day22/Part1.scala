package aoc2019.day22

import Technique.*

private val DeckSize = 10007

def part1(input: Input): Int =
  val deck = simulate(input.techniques, DeckSize)
  deck.indexOf(2019)

private def simulate(techniques: Vector[Technique], deckSize: Int): Vector[Int] =
  var deck = (0 until deckSize).toVector
  for technique <- techniques do
    deck = technique match
      case DealIntoNewStack            => deck.reverse
      case Cut(n)                      =>
        val actualN = ((n % deckSize) + deckSize) % deckSize
        deck.drop(actualN) ++ deck.take(actualN)
      case DealWithIncrement(n)        =>
        val result = new Array[Int](deckSize)
        var pos = 0
        for card <- deck do
          result(pos) = card
          pos = (pos + n) % deckSize
        result.toVector
  deck
end simulate
