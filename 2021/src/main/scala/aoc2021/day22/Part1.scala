package aoc2021.day22

/** The bounded region that part 1 considers. */
private val initializationRegion: Cuboid =
  Cuboid(AxisRange(-50, 50), AxisRange(-50, 50), AxisRange(-50, 50))

/** The number of integer coordinates along each axis of the initialization region. */
private val gridSide: Int = 101

/** Count the cubes left on in the initialization region after every step has run. */
def part1(input: Input): Long =
  val grid = Array.fill(gridSide * gridSide * gridSide)(false)
  for step <- input.steps do
    step.cuboid.intersect(initializationRegion).foreach { cuboid =>
      val value = step.action == Action.On
      for
        x <- cuboid.x.lo to cuboid.x.hi
        y <- cuboid.y.lo to cuboid.y.hi
        z <- cuboid.z.lo to cuboid.z.hi
      do grid(cellIndex(x, y, z)) = value
    }
  grid.count(identity).toLong
end part1

private def cellIndex(x: Int, y: Int, z: Int): Int =
  val xOffset = x - initializationRegion.x.lo
  val yOffset = y - initializationRegion.y.lo
  val zOffset = z - initializationRegion.z.lo
  (xOffset * gridSide + yOffset) * gridSide + zOffset
