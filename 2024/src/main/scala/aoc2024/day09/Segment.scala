package aoc2024.day09

/** One maximal run of blocks in the dense disk map. */
enum Segment:
  case FileSpan(id: Int, length: Int)
  case FreeSpan(length: Int)
end Segment
