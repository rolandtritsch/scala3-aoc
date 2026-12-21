package aoc2023.day22

/** An axis-aligned sand brick with each axis ordered from low to high. */
final case class Brick(xMin: Int, xMax: Int, yMin: Int, yMax: Int, zMin: Int, zMax: Int)

/** Build a brick from its two endpoints, ordering each axis low to high. */
def brickBetween(start: Coordinate, end: Coordinate): Brick = Brick(
  math.min(start.x, end.x),
  math.max(start.x, end.x),
  math.min(start.y, end.y),
  math.max(start.y, end.y),
  math.min(start.z, end.z),
  math.max(start.z, end.z),
)
end brickBetween

/** Every (x, y) column the brick occupies. */
def footprint(brick: Brick): Seq[(Int, Int)] =
  for
    x <- brick.xMin to brick.xMax
    y <- brick.yMin to brick.yMax
  yield (x, y)

/** Move the brick straight down by the given number of layers. */
def drop(brick: Brick, layers: Int): Brick = brick
  .copy(zMin = brick.zMin - layers, zMax = brick.zMax - layers)

/** True when the brick is a straight line of cubes rather than a solid block. */
def isStraightLine(brick: Brick): Boolean =
  Seq(brick.xMax > brick.xMin, brick.yMax > brick.yMin, brick.zMax > brick.zMin).count(identity) <=
    1
