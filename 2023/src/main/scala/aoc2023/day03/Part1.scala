package aoc2023.day03

/** Sum every engine number that is orthogonally or diagonally adjacent to a symbol. */
def part1(schematic: Schematic): Int =
  val symbolCells = schematic.symbols.map(_.position).toSet
  schematic.numbers.withFilter(number =>
    number.positions.exists(pos => adjacent(pos).exists(symbolCells.contains))
  ).map(_.value).sum
