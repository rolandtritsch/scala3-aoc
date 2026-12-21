package aoc2021.day17

import scala.annotation.tailrec

import aoc2021.util.AocError

/** The probe's inclusive target area, validated to lie forward of and at or below the launch point.
  */
final case class TargetArea(xMin: Int, xMax: Int, yMin: Int, yMax: Int)

/** True when `(x, y)` lies inside the target area, inclusive of its bounds. */
def withinTarget(area: TargetArea, x: Int, y: Int): Boolean = x >= area.xMin && x <= area.xMax &&
  y >= area.yMin && y <= area.yMax

private val pattern = """target area: x=(-?\d+)\.\.(-?\d+), y=(-?\d+)\.\.(-?\d+)""".r

/** Slow the horizontal velocity by one toward zero. */
private def drag(velocityX: Int): Int =
  if velocityX > 0 then velocityX - 1 else if velocityX < 0 then velocityX + 1 else 0

/** Simulate a shot from the launch point until it enters the area or falls below it for good. */
def reachesTarget(area: TargetArea, velocityX: Int, velocityY: Int): Boolean =
  // Once y drops below the area it only keeps falling, so the simulation can stop there.
  @tailrec
  def step(x: Int, y: Int, stepX: Int, stepY: Int): Boolean =
    val nextX = x + stepX
    val nextY = y + stepY
    if withinTarget(area, nextX, nextY) then true
    else if nextY < area.yMin then false
    else step(nextX, nextY, drag(stepX), stepY - 1)
  end step
  step(0, 0, velocityX, velocityY)
end reachesTarget

/** Parse the single `target area: x=a..b, y=c..d` line and validate its bounds. */
def parse(filename: String, input: String): Either[AocError, TargetArea] = input.trim match
  case pattern(x1, x2, y1, y2) =>
    for
      xMin <- x1.toIntOption.toRight(invalidFormat(filename, input))
      xMax <- x2.toIntOption.toRight(invalidFormat(filename, input))
      yMin <- y1.toIntOption.toRight(invalidFormat(filename, input))
      yMax <- y2.toIntOption.toRight(invalidFormat(filename, input))
      area <- validateArea(filename, TargetArea(xMin, xMax, yMin, yMax))
    yield area
  case _ => Left(invalidFormat(filename, input))
end parse

/** Reject ranges that are not ascending or that the bounded velocity search cannot cover.
  *
  * The puzzle's trench lies ahead of and below the launch point; assuming that lets both parts
  * bound the horizontal and vertical velocities without scanning infinitely.
  */
private def validateArea(filename: String, area: TargetArea): Either[AocError, TargetArea] =
  val reason =
    if area.xMin > area.xMax then Some("x range must be ascending")
    else if area.yMin > area.yMax then Some("y range must be ascending")
    else if area.xMin < 0 then Some("target area must lie forward of the launch point")
    else Option.when(area.yMax > 0)("target area must lie at or below the launch point")
  reason match
    case Some(message) => Left(AocError.ValidationError(s"$filename: $message"))
    case None          => Right(area)
end validateArea

private def invalidFormat(filename: String, input: String): AocError = AocError
  .ParseError(filename, s"expected 'target area: x=a..b, y=c..d', found '$input'")
