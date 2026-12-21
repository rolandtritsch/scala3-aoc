package aoc2022.day22

/** A signed unit vector along one of the cube's three axes. */
enum CubeVector(val x: Int, val y: Int, val z: Int):
  case PosX extends CubeVector(1, 0, 0)
  case NegX extends CubeVector(-1, 0, 0)
  case PosY extends CubeVector(0, 1, 0)
  case NegY extends CubeVector(0, -1, 0)
  case PosZ extends CubeVector(0, 0, 1)
  case NegZ extends CubeVector(0, 0, -1)
end CubeVector

/** The signed axis vector with the given components, if it is a unit axis. */
def cubeVector(x: Int, y: Int, z: Int): Option[CubeVector] = CubeVector.values
  .find(vector => vector.x == x && vector.y == y && vector.z == z)

/** The opposite signed axis vector. */
def negate(vector: CubeVector): CubeVector = cubeVector(-vector.x, -vector.y, -vector.z)
  .getOrElse(vector)

/** Cross product of two signed axis vectors; None when they are parallel. */
def cross(left: CubeVector, right: CubeVector): Option[CubeVector] =
  val x = left.y * right.z - left.z * right.y
  val y = left.z * right.x - left.x * right.z
  val z = left.x * right.y - left.y * right.x
  cubeVector(x, y, z)
