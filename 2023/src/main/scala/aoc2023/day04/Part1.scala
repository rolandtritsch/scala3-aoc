package aoc2023.day04

/** Total point value of all scratchcards in the pile. */
def part1(cards: Seq[Card]): Long = cards.map(points).sum
