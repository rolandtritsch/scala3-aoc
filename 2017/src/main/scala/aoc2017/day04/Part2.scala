package aoc2017.day04

def part2(input: Input): Int = input.passphrases.foldLeft(0) { (count, passphrase) =>
  val words = passphrase.words
  val sortedWords = words.map(_.sorted)
  if sortedWords.length == sortedWords.toSet.size then count + 1 else count
}
