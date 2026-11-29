package aoc2017.day01

def part1(input: Input): Int =
  val digits = input.digits
  val n = digits.length
  (0 until n).foldLeft(0) { (sum, i) =>
    val current = digits(i).value
    val next = digits((i + 1) % n).value
    if current == next then sum + current else sum
  }

end part1
