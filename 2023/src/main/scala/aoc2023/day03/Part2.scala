package aoc2023.day03

/** Sum the gear ratios of every `*` symbol adjacent to exactly two part numbers. */
def part2(schematic: Schematic): Int = schematic.symbols
  .collect { case SymbolCell(SymbolKind.Gear, position) => position }
  .flatMap(gear => gearRatio(schematic, gear)).sum

/** Product of the two part numbers touching a gear, or none when the count is not exactly two. */
private def gearRatio(schematic: Schematic, gear: Position): Option[Int] =
  val values = schematic.numbers
    .withFilter(number => number.positions.exists(position => adjacent(position).contains(gear)))
    .map(_.value)
  Option.when(values.size == 2)(values.product)
