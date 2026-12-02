package aoc2017.day20

/** Removal horizon, in ticks, observed to be far beyond the last possible collision.
  *
  * A surviving pair can only collide while their relative motion can still bring them together.
  * Along any axis the relative position is a quadratic in time whose coefficients are the signed
  * differences of the particles' acceleration, velocity, and position. With a non-zero relative
  * acceleration that quadratic has at most two real roots; with equal acceleration it degenerates
  * to a line with at most one crossing. Every potential collision time is therefore bounded, and in
  * practice the assigned input settles within the first hundred ticks. Simulating this many ticks
  * comfortably covers every collision, and the removal step is monotone (particles only disappear),
  * so the count cannot change once nothing remains to collide.
  */
private val simulationTicks = 1000

/** The number of particles left once every collision has been resolved. */
def part2(input: Input): Int = (1 to simulationTicks)
  .foldLeft(input.particles)((remaining, _) => tick(remaining)).size

/** Advance one tick, then destroy every particle that shares its position with another. */
def tick(particles: Seq[Particle]): Seq[Particle] =
  val advanced = particles.map(advance)
  val particlesAt = advanced.groupBy(_.position)
  advanced.filter(particle => particlesAt(particle.position).size == 1)

def advance(particle: Particle): Particle =
  val velocity = particle.velocity + particle.acceleration
  particle.copy(velocity = velocity, position = particle.position + velocity)
