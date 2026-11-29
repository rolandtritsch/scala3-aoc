package aoc2017.day04

def part1(input: Input): Int = input.passphrases.foldLeft(0) { (count, passphrase) =>
  val words = passphrase.words
  if words.length == words.toSet.size then count + 1 else count
}
