package aoc2018.day03

/** Count square inches of fabric covered by two or more claims. */
def part1(claims: Seq[Claim]): Int =
  val gridWidth = claims.map(claim => claim.left + claim.width).maxOption.getOrElse(0)
  val gridHeight = claims.map(claim => claim.top + claim.height).maxOption.getOrElse(0)
  val fabric = Array.ofDim[Int](gridWidth * gridHeight)
  claims.foreach(claim => markClaim(fabric, gridWidth, claim))
  fabric.count(_ >= 2)
end part1

private def markClaim(fabric: Array[Int], gridWidth: Int, claim: Claim): Unit = for
  x <- claim.left until (claim.left + claim.width)
  y <- claim.top until (claim.top + claim.height)
do fabric(y * gridWidth + x) += 1
