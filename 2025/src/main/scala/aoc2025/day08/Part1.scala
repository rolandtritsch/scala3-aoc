package aoc2025.day08

/** Multiply the sizes of the three largest circuits after connecting the 1000 closest pairs. */
def part1(playground: Playground): Long = largestProduct(playground, 1000)

/** Multiply the three largest circuit sizes after connecting the `connections` closest pairs.
  *
  * Connecting pairs in ascending straight-line distance is Kruskal-style union-find: each pair
  * joins its two circuits unless they are already the same. Squared distance orders pairs
  * identically to distance without taking square roots.
  */
def largestProduct(playground: Playground, connections: Int): Long =
  val boxes = playground.boxes.toVector
  val initial: (Vector[Int], Vector[Int]) = (boxes.indices.toVector, Vector.fill(boxes.length)(1))
  val (parents, sizes) = closestPairs(boxes).take(connections)
    .foldLeft(initial) { case ((links, components), (_, i, j)) => union(links, components, i, j) }
  boxes.indices.withFilter(index => parents(index) == index).map(index => sizes(index).toLong)
    .sorted.reverse.take(3).product
end largestProduct
