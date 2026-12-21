package aoc2021.day19

/** A beacon or scanner position in three-dimensional space. */
final case class Point3(x: Int, y: Int, z: Int)
end Point3

private[day19] def addPoints(a: Point3, b: Point3): Point3 = Point3(a.x + b.x, a.y + b.y, a.z + b.z)

private[day19] def subtractPoints(a: Point3, b: Point3): Point3 =
  Point3(a.x - b.x, a.y - b.y, a.z - b.z)
