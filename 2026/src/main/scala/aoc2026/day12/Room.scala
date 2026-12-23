package aoc2026.day12

/** One room type from the schematic: its recursive template and its mundane layout. */
final case class Room(name: Char, recursive: Seq[Seq[Char]], mundane: Seq[Seq[Boolean]])
end Room
