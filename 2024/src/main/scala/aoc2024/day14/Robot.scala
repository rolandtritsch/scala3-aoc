package aoc2024.day14

/** One robot with its starting position and wrapped per-second velocity. */
final case class Robot(position: Position, velocity: Velocity)

/** Compute a robot's wrapped position after `seconds` have elapsed in `space`. */
def positionAfter(robot: Robot, space: Space, seconds: Long): Position = Position(
  Math.floorMod(robot.position.x + robot.velocity.dx * seconds, space.width),
  Math.floorMod(robot.position.y + robot.velocity.dy * seconds, space.height),
)
