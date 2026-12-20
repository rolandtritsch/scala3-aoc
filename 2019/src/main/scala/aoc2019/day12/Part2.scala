package aoc2019.day12

import scala.annotation.tailrec

/** Greatest common divisor of two non-negative Long values. */
private def gcd(a: Long, b: Long): Long = if b == 0 then a else gcd(b, a % b)

/** Least common multiple of two Long values. */
private def lcm(a: Long, b: Long): Long = a / gcd(a, b) * b

/** Find the period (number of steps before returning to the initial state) for a single axis.
  *
  * The x, y, and z dimensions evolve independently because gravity and velocity updates for one
  * axis do not depend on the values of the other axes. We simulate the 1D system until the
  * positions and velocities on this axis match their initial values.
  */
private def axisPeriod(initPos: Vector[Int], initVel: Vector[Int]): Long =
  @tailrec
  def loop(pos: Vector[Int], vel: Vector[Int], steps: Long): Long =
    if steps > 0 && pos == initPos && vel == initVel then steps
    else
      val newVel = pos.indices.toVector.map { i =>
        vel(i) +
          pos.indices.map(j => if pos(j) > pos(i) then 1 else if pos(j) < pos(i) then -1 else 0).sum
      }
      val newPos = pos.indices.toVector.map(i => pos(i) + newVel(i))
      loop(newPos, newVel, steps + 1)
  end loop
  loop(initPos, initVel, 0L)
end axisPeriod

/** Number of steps before the moons' positions and velocities exactly match the initial state.
  *
  * Each axis is independent, so we find the period for each axis and take the LCM.
  */
def part2(system: System): Long =
  val moons = system.moons.toVector
  val xPeriod = axisPeriod(moons.map(_.pos.x), moons.map(_.vel.x))
  val yPeriod = axisPeriod(moons.map(_.pos.y), moons.map(_.vel.y))
  val zPeriod = axisPeriod(moons.map(_.pos.z), moons.map(_.vel.z))
  lcm(lcm(xPeriod, yPeriod), zPeriod)
end part2
