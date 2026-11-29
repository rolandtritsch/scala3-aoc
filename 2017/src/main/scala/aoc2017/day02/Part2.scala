package aoc2017.day02

def part2(input: Input): Int = input.rows.foldLeft(0) { (sum, row) =>
  val values = row.values
  val result = values.combinations(2).collectFirst {
    case Seq(a, b) if a % b == 0 => a / b
    case Seq(a, b) if b % a == 0 => b / a
  }.getOrElse(0)
  sum + result
}

end part2
