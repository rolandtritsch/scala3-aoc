package aoc2017.day20

/** A three-dimensional value used for a particle's position, velocity, and acceleration. */
final case class Vector3(x: Long, y: Long, z: Long):

  /** The Manhattan magnitude: the sum of the absolute coordinate values. */
  def manhattan: Long = math.abs(x) + math.abs(y) + math.abs(z)

end Vector3
