package aoc2021.day22

/** An axis-aligned cuboid of cubes, inclusive on every face. */
final case class Cuboid(x: AxisRange, y: AxisRange, z: AxisRange):

  /** The overlap of this cuboid with `other`, or None when they are disjoint. */
  def intersect(other: Cuboid): Option[Cuboid] =
    for
      xRange <- x.intersect(other.x)
      yRange <- y.intersect(other.y)
      zRange <- z.intersect(other.z)
    yield Cuboid(xRange, yRange, zRange)
  end intersect

end Cuboid
