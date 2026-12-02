package aoc2017.day20

/** The particle that stays closest to the origin in the long term.
  *
  * Each particle's Manhattan distance is dominated, over time, by its acceleration magnitude, so
  * the smallest acceleration magnitude wins. Ties are broken by the magnitudes of velocity and then
  * the initial position, since a slower, closer start stays nearer once acceleration is equal.
  */
def part1(input: Input): Int = input.particles.zipWithIndex.minBy { case (particle, _) =>
  (particle.acceleration.manhattan, particle.velocity.manhattan, particle.position.manhattan)
}._2
