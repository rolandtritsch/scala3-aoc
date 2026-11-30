package aoc2017.day11

final case class CubeCoord(x: Int, y: Int, z: Int):
  def +(that: CubeCoord): CubeCoord = CubeCoord(x + that.x, y + that.y, z + that.z)

  def distance: Int = math.max(math.max(x.abs, y.abs), z.abs)

object CubeCoord:
  val origin: CubeCoord = CubeCoord(0, 0, 0)

  def fromDirection(dir: Direction): CubeCoord = dir match
    case Direction.N  => CubeCoord(0, -1, 1)
    case Direction.NE => CubeCoord(1, -1, 0)
    case Direction.SE => CubeCoord(1, 0, -1)
    case Direction.S  => CubeCoord(0, 1, -1)
    case Direction.SW => CubeCoord(-1, 1, 0)
    case Direction.NW => CubeCoord(-1, 0, 1)
  end fromDirection

end CubeCoord
