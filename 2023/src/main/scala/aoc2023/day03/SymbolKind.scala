package aoc2023.day03

/** What a non-digit, non-empty schematic cell means for the puzzle. */
enum SymbolKind:
  /** A `*` cell: a gear when exactly two part numbers are adjacent to it. */
  case Gear

  /** Any other symbol, which only marks adjacent numbers as part numbers. */
  case Other
end SymbolKind
