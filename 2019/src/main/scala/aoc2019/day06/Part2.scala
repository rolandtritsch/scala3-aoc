package aoc2019.day06

import scala.annotation.tailrec

/** Minimum number of orbital transfers from YOU to SAN. We start from the object YOU are orbiting
  * and need to reach the object SAN is orbiting. The answer is the distance between those two nodes
  * in the tree, i.e. the sum of each node's distance to their first common ancestor.
  */
def part2(input: OrbitMap): Int =
  // The puzzle input always contains YOU and SAN, so `.get` is safe here.
  val youParent = input.parent("YOU")
  val sanParent = input.parent("SAN")

  @tailrec
  def pathToCom(obj: String, acc: List[String]): List[String] = input.parent.get(obj) match
    case None    => obj :: acc
    case Some(p) => pathToCom(p, obj :: acc)

  val youPath = pathToCom(youParent, Nil)
  val sanPath = pathToCom(sanParent, Nil)

  // Find the first (closest to COM) common ancestor — the two paths share a suffix from COM
  // outward, so walk from COM forward until they diverge.  If they never diverge the common
  // ancestor is the last element of the shorter path; the distance from each node to that
  // common ancestor is 0, so the answer is 0.
  val divergence = youPath.zip(sanPath).indexWhere { case (a, b) => a != b }
  if divergence < 0 then 0 else (youPath.length - divergence) + (sanPath.length - divergence)
end part2
