package aoc2016.day24

/** The fewest steps to start at landmark 0 and visit every other landmark at least once.
  *
  * The robot only needs the shortest distance between each pair of landmarks, so the map reduces to
  * a complete weighted graph. Held-Karp dynamic programming over the visited subset then finds the
  * shortest route that starts at 0 and covers every landmark. Returns `None` if some landmark is
  * unreachable.
  */
def part1(input: Input): Option[Int] =
  val landmarks = input.landmarks
  val count = landmarks.size
  val rows = Vector.tabulate(count)(from =>
    Vector
      .tabulate(count)(to => shortestPath(input, landmarks(from).position, landmarks(to).position))
  )
  buildMatrix(rows).map(distances => tour(distances, 0, 1, Map.empty)._1)
end part1

/** Collapse the per-pair `Option` distances into a matrix, or `None` if any pair is unreachable. */
private def buildMatrix(rows: Vector[Vector[Option[Int]]]): Option[Vector[Vector[Int]]] = rows
  .foldLeft[Option[Vector[Vector[Int]]]](Some(Vector.empty)) { (matrix, row) =>
    for
      accumulated <- matrix
      values <- row.foldLeft[Option[Vector[Int]]](Some(Vector.empty)) { (inner, distance) =>
        for
          cells <- inner
          value <- distance
        yield cells :+ value
      }
    yield accumulated :+ values
  }
end buildMatrix

/** Held-Karp recursion returning the best remaining cost and the updated memo.
  *
  * `current` is the landmark index the robot stands on and `visited` is the bitmask of landmarks
  * already covered, including the start at index 0. The memo is threaded functionally so repeated
  * subproblems are solved once without mutable state.
  */
private def tour(
    distances: Vector[Vector[Int]],
    current: Int,
    visited: Int,
    memo: Map[(Int, Int), Int],
): (Int, Map[(Int, Int), Int]) = memo.get((current, visited)) match
  case Some(cost) => (cost, memo)
  case None       =>
    val count = distances.size
    val remaining = (0 until count).filter(next => (visited & (1 << next)) == 0)
    if remaining.isEmpty then (0, memo.updated((current, visited), 0))
    else
      val (best, updated) = remaining
        .foldLeft((Int.MaxValue, memo)) { case ((bestSoFar, cache), next) =>
          val (sub, nextCache) = tour(distances, next, visited | (1 << next), cache)
          val candidate = distances(current)(next) + sub
          if candidate < bestSoFar then (candidate, nextCache) else (bestSoFar, nextCache)
        }
      (best, updated.updated((current, visited), best))
end tour
