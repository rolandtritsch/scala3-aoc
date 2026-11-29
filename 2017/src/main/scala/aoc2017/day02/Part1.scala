package aoc2017.day02

def part1(input: Input): Int = input.rows.foldLeft(0) { (sum, row) =>
  val values = row.values
  val min = values.min
  val max = values.max
  sum + (max - min)
}

end part1
