package aoc2025.day08

import aoc2025.util.AocError

/** Multiply the X coordinates of the last pair connected before every box shares one circuit.
  *
  * Pairs are tried in ascending distance, exactly as in part 1, and the connection that leaves a
  * single circuit identifies the pair the Elves must measure.
  */
def part2(playground: Playground): Either[AocError, Long] =
  val boxes = playground.boxes.toVector
  if boxes.length < 2 then
    Left(AocError.ValidationError("expected at least two junction boxes to connect"))
  else
    @scala.annotation.tailrec
    def connect(
        remaining: List[(Long, Int, Int)],
        parents: Vector[Int],
        sizes: Vector[Int],
        components: Int,
    ): Option[(Int, Int)] = remaining match
      case Nil               => None
      case (_, i, j) :: rest =>
        if find(parents, i) == find(parents, j) then connect(rest, parents, sizes, components)
        else
          val (nextParents, nextSizes) = union(parents, sizes, i, j)
          if components == 2 then Some((i, j))
          else connect(rest, nextParents, nextSizes, components - 1)
    end connect
    connect(
      closestPairs(boxes).toList,
      boxes.indices.toVector,
      Vector.fill(boxes.length)(1),
      boxes.length,
    ).map { case (i, j) => boxes(i).x.toLong * boxes(j).x.toLong }
      .toRight(AocError.ValidationError("no connection completed the circuit"))
end part2
