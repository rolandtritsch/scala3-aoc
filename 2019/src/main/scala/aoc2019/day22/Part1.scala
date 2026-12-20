package aoc2019.day22

import aoc2019.day22.Technique.*

private val DeckSize = 10007

def part1(input: Input): Int =
  val deck = simulate(input.techniques, DeckSize)
  deck.indexOf(2019)

private def simulate(techniques: Vector[Technique], deckSize: Int): Vector[Int] = techniques
  .foldLeft((0 until deckSize).toVector): (deck, technique) =>
    technique match
      case DealIntoNewStack => deck.reverse
      case Cut(n)           =>
        val actualN = ((n % deckSize) + deckSize) % deckSize
        deck.drop(actualN) ++ deck.take(actualN)
      case DealWithIncrement(n) => dealWithIncrement(deck, deckSize, n)
end simulate

private def dealWithIncrement(deck: Vector[Int], deckSize: Int, increment: Int): Vector[Int] =
  val result = new Array[Int](deckSize)
  deck.zipWithIndex.foreach: (card, idx) =>
    result((idx * increment) % deckSize) = card
  result.toVector
