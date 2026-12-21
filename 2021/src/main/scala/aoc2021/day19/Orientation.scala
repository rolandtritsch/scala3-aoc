package aoc2021.day19

/** One of the 24 proper rotations of the cube, represented by the signed local axes that become the
  * canonical x, y, and z coordinates.
  */
opaque type Orientation = (SignedAxis, SignedAxis, SignedAxis)

private def allSignedAxes: Seq[SignedAxis] =
  for
    axis <- Axis.values.toSeq
    sign <- Sign.values.toSeq
  yield SignedAxis(axis, sign)

private def axisComponent(point: Point3, axis: Axis): Int = axis match
  case Axis.X => point.x
  case Axis.Y => point.y
  case Axis.Z => point.z

private def signFactor(sign: Sign): Int = sign match
  case Sign.Positive => 1
  case Sign.Negative => -1

private def signedComponent(point: Point3, signedAxis: SignedAxis): Int =
  axisComponent(point, signedAxis.axis) * signFactor(signedAxis.sign)

private def basisVector(signedAxis: SignedAxis): Point3 =
  val vector = signedAxis.axis match
    case Axis.X => Point3(1, 0, 0)
    case Axis.Y => Point3(0, 1, 0)
    case Axis.Z => Point3(0, 0, 1)
  val factor = signFactor(signedAxis.sign)
  Point3(vector.x * factor, vector.y * factor, vector.z * factor)
end basisVector

private def crossProduct(a: Point3, b: Point3): Point3 =
  Point3(a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x)

private def directionOf(value: Int): Sign = if value > 0 then Sign.Positive else Sign.Negative

private def signedAxisFromVector(vector: Point3): Option[SignedAxis] =
  if vector.x != 0 then Some(SignedAxis(Axis.X, directionOf(vector.x)))
  else if vector.y != 0 then Some(SignedAxis(Axis.Y, directionOf(vector.y)))
  else Option.when(vector.z != 0)(SignedAxis(Axis.Z, directionOf(vector.z)))

private[day19] val allOrientations: Seq[Orientation] =
  val signedAxes = allSignedAxes
  for
    xBasis <- signedAxes
    yBasis <- signedAxes if yBasis.axis != xBasis.axis
    zBasis <- signedAxisFromVector(crossProduct(basisVector(xBasis), basisVector(yBasis))).toSeq
  yield (xBasis, yBasis, zBasis)

/** Express `point`, given in a scanner's local frame, in the canonical frame. */
private[day19] def rotate(orientation: Orientation, point: Point3): Point3 =
  val (xBasis, yBasis, zBasis) = orientation
  Point3(
    signedComponent(point, xBasis),
    signedComponent(point, yBasis),
    signedComponent(point, zBasis),
  )
end rotate
