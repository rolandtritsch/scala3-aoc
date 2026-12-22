package aoc2023.day24

/** Sum of the rock's initial X, Y, and Z coordinates when it hits every hailstone in a throw. */
def part2(hailstones: Seq[Hailstone]): Option[Long] =
  for
    velocity <- rockVelocity(hailstones)
    position <- rockPosition(hailstones, velocity)
    answer <- confirmedAnswer(hailstones, position, velocity)
  yield answer
end part2

private val zeroVector: ExactVector = ExactVector(BigInt(0), BigInt(0), BigInt(0))

/** Exact vector difference. */
private def subtract(left: ExactVector, right: ExactVector): ExactVector =
  ExactVector(left.x - right.x, left.y - right.y, left.z - right.z)

/** Exact vector negation. */
private def negate(vector: ExactVector): ExactVector = ExactVector(-vector.x, -vector.y, -vector.z)

/** Exact vector cross product. */
private def cross(left: ExactVector, right: ExactVector): ExactVector = ExactVector(
  left.y * right.z - left.z * right.y,
  left.z * right.x - left.x * right.z,
  left.x * right.y - left.y * right.x,
)

/** Exact vector dot product. */
private def dot(left: ExactVector, right: ExactVector): BigInt = left.x * right.x +
  left.y * right.y + left.z * right.z

/** Determinant of the matrix whose rows are the three given vectors. */
private def determinant(first: ExactVector, second: ExactVector, third: ExactVector): BigInt =
  dot(first, cross(second, third))

/** A hailstone's initial position in exact arithmetic. */
private def exactPosition(hailstone: Hailstone): ExactVector = ExactVector(
  BigInt(hailstone.position.x),
  BigInt(hailstone.position.y),
  BigInt(hailstone.position.z),
)

/** A hailstone's velocity in exact arithmetic. */
private def exactVelocity(hailstone: Hailstone): ExactVector = ExactVector(
  BigInt(hailstone.velocity.x),
  BigInt(hailstone.velocity.y),
  BigInt(hailstone.velocity.z),
)

/** How the rock gains on a hailstone: the hailstone's velocity minus the rock's. */
private def relativeDirection(hailstone: Hailstone, velocity: ExactVector): ExactVector =
  subtract(exactVelocity(hailstone), velocity)

/** Every pair of hailstones in input order.
  *
  * A `LazyList` so the searches can stop as soon as they have the pairs they need instead of
  * materializing all pair combinations up front.
  */
private def hailstonePairs(hailstones: Seq[Hailstone]): LazyList[(Hailstone, Hailstone)] =
  hailstones match
    case head +: tail => LazyList.from(tail).map((second: Hailstone) => (head, second)) ++
        hailstonePairs(tail)
    case _ => LazyList.empty

/** The velocity equation contributed by one pair of hailstones.
  *
  * The rock meets both hailstones at one shared position only when the offset between the
  * hailstones lies in the span of the two relative directions, so their scalar triple product
  * vanishes. That triple product is linear in the rock's velocity: one equation per pair.
  */
private def pairEquation(first: Hailstone, second: Hailstone): Option[VelocityEquation] =
  val offset = subtract(exactPosition(first), exactPosition(second))
  val relativeVelocity = subtract(exactVelocity(first), exactVelocity(second))
  val coefficients = cross(offset, relativeVelocity)
  Option.unless(coefficients == zeroVector)(
    VelocityEquation(coefficients, dot(offset, cross(exactVelocity(first), exactVelocity(second))))
  )
end pairEquation

/** Every distinguishable velocity equation implied by the hailstones' pairs, in input order. */
private def pairEquations(hailstones: Seq[Hailstone]): LazyList[VelocityEquation] =
  hailstonePairs(hailstones).flatMap { case (first, second) =>
    pairEquation(first, second) match
      case Some(equation) => LazyList(equation)
      case None           => LazyList.empty
  }
end pairEquations

/** True when the candidate's coefficient vector adds a new dimension to the accepted ones. */
private def spansMoreDimension(
    accepted: List[VelocityEquation],
    candidate: VelocityEquation,
): Boolean = accepted match
  case Nil                  => candidate.coefficients != zeroVector
  case first :: Nil         => cross(first.coefficients, candidate.coefficients) != zeroVector
  case first :: second :: _ =>
    determinant(first.coefficients, second.coefficients, candidate.coefficients) != 0
end spansMoreDimension

/** Greedily keep independent velocity equations, stopping once three span velocity space. */
private def independentEquations(
    remaining: LazyList[VelocityEquation],
    accepted: List[VelocityEquation],
): List[VelocityEquation] =
  if accepted.length >= 3 then accepted
  else
    remaining match
      case LazyList()    => accepted
      case head #:: tail =>
        if spansMoreDimension(accepted, head) then independentEquations(tail, head :: accepted)
        else independentEquations(tail, accepted)
end independentEquations

/** Solve the rock's velocity from the first three independent equations its pairs provide. */
private def rockVelocity(hailstones: Seq[Hailstone]): Option[ExactVector] =
  independentEquations(pairEquations(hailstones), Nil) match
    case first :: second :: third :: Nil => solveVelocity(first, second, third)
    case _                               => None

/** Solve three independent velocity equations by Cramer's rule, requiring a whole velocity. */
private def solveVelocity(
    first: VelocityEquation,
    second: VelocityEquation,
    third: VelocityEquation,
): Option[ExactVector] =
  val common = determinant(first.coefficients, second.coefficients, third.coefficients)
  if common == 0 then None
  else
    val xNumerator = determinant(
      ExactVector(first.rhs, first.coefficients.y, first.coefficients.z),
      ExactVector(second.rhs, second.coefficients.y, second.coefficients.z),
      ExactVector(third.rhs, third.coefficients.y, third.coefficients.z),
    )
    val yNumerator = determinant(
      ExactVector(first.coefficients.x, first.rhs, first.coefficients.z),
      ExactVector(second.coefficients.x, second.rhs, second.coefficients.z),
      ExactVector(third.coefficients.x, third.rhs, third.coefficients.z),
    )
    val zNumerator = determinant(
      ExactVector(first.coefficients.x, first.coefficients.y, first.rhs),
      ExactVector(second.coefficients.x, second.coefficients.y, second.rhs),
      ExactVector(third.coefficients.x, third.coefficients.y, third.rhs),
    )
    Option.when(xNumerator % common == 0 && yNumerator % common == 0 && zNumerator % common == 0)(
      ExactVector(xNumerator / common, yNumerator / common, zNumerator / common)
    )
end solveVelocity

/** The first pair of hailstones the rock approaches from different directions. */
private def firstConvergingPair(
    hailstones: Seq[Hailstone],
    velocity: ExactVector,
): Option[ConvergingPair] = hailstonePairs(hailstones).find { case (first, second) =>
  cross(relativeDirection(first, velocity), relativeDirection(second, velocity)) != zeroVector
}.map { case (first, second) => ConvergingPair(first, second) }
end firstConvergingPair

/** Solve the rock's initial position from the first converging pair and its known velocity. */
private def rockPosition(hailstones: Seq[Hailstone], velocity: ExactVector): Option[ExactVector] =
  for
    pair <- firstConvergingPair(hailstones, velocity)
    time <- collisionTime(pair, velocity)
    position <- integralPosition(pair, velocity, time)
  yield position
end rockPosition

/** The rock's collision time with the pair's first stone, from both stones' relative directions. */
private def collisionTime(pair: ConvergingPair, velocity: ExactVector): Option[CollisionTime] =
  val firstDirection = relativeDirection(pair.first, velocity)
  val secondDirection = negate(relativeDirection(pair.second, velocity))
  val offset = subtract(exactPosition(pair.second), exactPosition(pair.first))
  planarTime(
    firstDirection.x,
    firstDirection.y,
    secondDirection.x,
    secondDirection.y,
    offset.x,
    offset.y,
  ).orElse(planarTime(
    firstDirection.x,
    firstDirection.z,
    secondDirection.x,
    secondDirection.z,
    offset.x,
    offset.z,
  )).orElse(planarTime(
    firstDirection.y,
    firstDirection.z,
    secondDirection.y,
    secondDirection.z,
    offset.y,
    offset.z,
  ))
end collisionTime

/** Cramer's rule for the first stone's collision time on one pair of axes; None if parallel there.
  */
private def planarTime(
    firstX: BigInt,
    firstY: BigInt,
    secondX: BigInt,
    secondY: BigInt,
    offsetX: BigInt,
    offsetY: BigInt,
): Option[CollisionTime] =
  val denominator = firstX * secondY - firstY * secondX
  Option.unless(denominator == 0)(CollisionTime(offsetX * secondY - offsetY * secondX, denominator))
end planarTime

/** The rock's initial position, kept only when every coordinate is a whole number. */
private def integralPosition(
    pair: ConvergingPair,
    velocity: ExactVector,
    time: CollisionTime,
): Option[ExactVector] =
  val start = exactPosition(pair.first)
  val direction = relativeDirection(pair.first, velocity)
  val xNumerator = start.x * time.denominator + direction.x * time.numerator
  val yNumerator = start.y * time.denominator + direction.y * time.numerator
  val zNumerator = start.z * time.denominator + direction.z * time.numerator
  Option.when(
    xNumerator % time.denominator == 0 && yNumerator % time.denominator == 0 &&
      zNumerator % time.denominator == 0
  )(ExactVector(
    xNumerator / time.denominator,
    yNumerator / time.denominator,
    zNumerator / time.denominator,
  ))
end integralPosition

/** True when the rock's trajectory reaches the hailstone at or after time zero. */
private def collides(hailstone: Hailstone, position: ExactVector, velocity: ExactVector): Boolean =
  val direction = relativeDirection(hailstone, velocity)
  val displacement = subtract(position, exactPosition(hailstone))
  if direction == zeroVector then displacement == zeroVector
  else
    cross(displacement, direction) == zeroVector &&
    nonNegativeTimeComponent(displacement, direction)
end collides

/** Whether the displacement points forward along the direction the rock gains on the stone. */
private def nonNegativeTimeComponent(displacement: ExactVector, direction: ExactVector): Boolean =
  if direction.x != 0 then displacement.x * direction.x >= 0
  else if direction.y != 0 then displacement.y * direction.y >= 0
  else displacement.z * direction.z >= 0

/** True when the rock collides with every hailstone at or after time zero. */
private def collidesWithAll(
    hailstones: Seq[Hailstone],
    position: ExactVector,
    velocity: ExactVector,
): Boolean = hailstones.forall(hailstone => collides(hailstone, position, velocity))

/** The puzzle answer, only when the rock really hits every hailstone. */
private def confirmedAnswer(
    hailstones: Seq[Hailstone],
    position: ExactVector,
    velocity: ExactVector,
): Option[Long] =
  if collidesWithAll(hailstones, position, velocity) then sumCoordinates(position) else None
end confirmedAnswer

/** Sum of the rock's initial coordinates, when that sum fits in a `Long`. */
private def sumCoordinates(position: ExactVector): Option[Long] =
  val sum = position.x + position.y + position.z
  Option.when(sum.isValidLong)(sum.toLong)
