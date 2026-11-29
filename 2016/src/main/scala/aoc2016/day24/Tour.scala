package aoc2016.day24

/** The complete weighted graph of shortest landmark-to-landmark distances.
  *
  * Returns `None` when any pair of landmarks is unreachable.
  */
private[day24] def distanceMatrix(input: Input): Option[Vector[Vector[Int]]] =
  val landmarks = input.landmarks
  val count = landmarks.size
  val rows = Vector.tabulate(count)(from =>
    Vector
      .tabulate(count)(to => shortestPath(input, landmarks(from).position, landmarks(to).position))
  )
  buildMatrix(rows)
end distanceMatrix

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

/** Held-Karp shortest route cost from `current` that covers every landmark.
  *
  * `visited` is the bitmask of landmarks already covered, including the start at index 0. When
  * `returnToStart` is set the route must finish back at landmark 0; otherwise it may end anywhere.
  * The memo is threaded functionally so each subproblem is solved once without mutable state.
  */
private[day24] def shortestTour(
    distances: Vector[Vector[Int]],
    current: Int,
    visited: Int,
    returnToStart: Boolean,
    memo: Map[(Int, Int), Int],
): (Int, Map[(Int, Int), Int]) = memo.get((current, visited)) match
  case Some(cost) => (cost, memo)
  case None       =>
    val count = distances.size
    val remaining = (0 until count).filter(next => (visited & (1 << next)) == 0)
    val (best, updated) =
      if remaining.isEmpty then
        val finish = if returnToStart then distances(current)(0) else 0
        (finish, memo)
      else
        remaining.foldLeft((Int.MaxValue, memo)) { case ((bestSoFar, cache), next) =>
          val (sub, nextCache) =
            shortestTour(distances, next, visited | (1 << next), returnToStart, cache)
          val candidate = distances(current)(next) + sub
          if candidate < bestSoFar then (candidate, nextCache) else (bestSoFar, nextCache)
        }
    (best, updated.updated((current, visited), best))
end shortestTour
