package aoc2018.day23

/** A cube with its precomputed `maxPossible` and `distToOrigin` scores. */
private final case class ScoredCube(cube: Cube, possible: Int, dist: Int)
