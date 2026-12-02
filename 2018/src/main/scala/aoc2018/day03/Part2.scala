package aoc2018.day03

/** Find the ID of the only claim that overlaps no other claim. */
def part2(claims: Seq[Claim]): Int =
  val gridWidth = claims.map(claim => claim.left + claim.width).maxOption.getOrElse(0)
  val gridHeight = claims.map(claim => claim.top + claim.height).maxOption.getOrElse(0)
  val fabric = Array.ofDim[Int](gridWidth * gridHeight)
  val overlapped = Array.ofDim[Boolean](claims.map(_.id).maxOption.getOrElse(0) + 1)
  claims.foreach(claim => markOverlap(fabric, gridWidth, overlapped, claim))
  // The puzzle guarantees exactly one non-overlapping claim; -1 is an unreachable fallback.
  claims.map(_.id).find(id => !overlapped(id)).getOrElse(-1)
end part2

private def markOverlap(
    fabric: Array[Int],
    gridWidth: Int,
    overlapped: Array[Boolean],
    claim: Claim,
): Unit = for
  x <- claim.left until (claim.left + claim.width)
  y <- claim.top until (claim.top + claim.height)
do
  val index = y * gridWidth + x
  fabric(index) match
    case 0     => fabric(index) = claim.id
    case -1    => overlapped(claim.id) = true
    case other =>
      overlapped(other) = true
      overlapped(claim.id) = true
      fabric(index) = -1
end markOverlap
