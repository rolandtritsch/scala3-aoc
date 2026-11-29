package aoc2017.day01

def part2(input: Input): Int =
  val digits = input.digits
  val n = digits.length
  val half = n / 2
  (0 until n).foldLeft(0) { (sum, i) =>
    val current = digits(i).value
    val opposite = digits((i + half) % n).value
    if current == opposite then sum + current else sum
  }

end part2
