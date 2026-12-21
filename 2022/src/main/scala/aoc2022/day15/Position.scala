package aoc2022.day15

/** An integer grid position. */
final case class Position(x: Long, y: Long)
end Position

/** Manhattan distance between two positions. */
def manhattanDistance(a: Position, b: Position): Long = math.abs(a.x - b.x) + math.abs(a.y - b.y)
