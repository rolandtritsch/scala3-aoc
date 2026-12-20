package aoc2019.day12

/** Apply gravity to a single moon based on all moons' positions. Returns the new velocity. */
private def applyGravity(moon: Moon, allMoons: Seq[Moon]): Vec3 = allMoons
  .foldLeft(Vec3(0, 0, 0)) { (delta, other) =>
    Vec3(
      delta.x + other.pos.x.compareTo(moon.pos.x),
      delta.y + other.pos.y.compareTo(moon.pos.y),
      delta.z + other.pos.z.compareTo(moon.pos.z),
    )
  }
end applyGravity

/** Advance the system by one time step: apply gravity then velocity. */
private[aoc2019] def step(system: System): System =
  val newMoons = system.moons.map { moon =>
    val deltaV = applyGravity(moon, system.moons)
    val newVel = moon.vel + deltaV
    Moon(moon.pos + newVel, newVel)
  }
  System(newMoons)
end step

/** Simulate for the given number of steps and return the total energy. */
private def simulate(system: System, steps: Int): System = (1 to steps)
  .foldLeft(system)((sys, _) => step(sys))

/** Simulate 1000 steps and return the total energy. */
def part1(system: System): Int = simulate(system, 1000).totalEnergy
