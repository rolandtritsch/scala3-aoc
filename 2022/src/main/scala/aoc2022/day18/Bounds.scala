package aoc2022.day18

/** Inclusive coordinate range covering the droplet plus one layer of outside air. */
final case class Bounds(minX: Int, maxX: Int, minY: Int, maxY: Int, minZ: Int, maxZ: Int)
end Bounds
