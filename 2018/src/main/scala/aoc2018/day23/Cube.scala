package aoc2018.day23

/** A cubic search region defined by its low corner and size. */
private final case class Cube(x: Int, y: Int, z: Int, size: Int):
  lazy val x2: Int = x + size - 1
  lazy val y2: Int = y + size - 1
  lazy val z2: Int = z + size - 1
