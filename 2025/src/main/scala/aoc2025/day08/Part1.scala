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
  val (parents, sizes) = closestPairs(boxes).sortBy { case (distance, i, j) => (distance, i, j) }
    .take(connections)
    .foldLeft(initial) { case ((links, components), (_, i, j)) => union(links, components, i, j) }
  boxes.indices.withFilter(index => parents(index) == index).map(index => sizes(index).toLong)
    .sorted.reverse.take(3).product
end largestProduct

/** Every unordered pair of boxes with its squared straight-line distance. */
private def closestPairs(boxes: Vector[JunctionBox]): Vector[(Long, Int, Int)] = boxes.indices
  .flatMap(i => ((i + 1) until boxes.length).map(j => (squaredDistance(boxes(i), boxes(j)), i, j)))
  .toVector

/** Squared euclidean distance between two boxes, kept in Long to avoid Int overflow. */
private def squaredDistance(a: JunctionBox, b: JunctionBox): Long =
  val dx = a.x.toLong - b.x.toLong
  val dy = a.y.toLong - b.y.toLong
  val dz = a.z.toLong - b.z.toLong
  dx * dx + dy * dy + dz * dz

/** Root of `index` in the disjoint-set forest. */
@scala.annotation.tailrec
private def find(parents: Vector[Int], index: Int): Int =
  val parent = parents(index)
  if parent == index then index else find(parents, parent)

/** Join the circuits of two boxes, keeping the larger circuit as the root. */
private def union(
    parents: Vector[Int],
    sizes: Vector[Int],
    a: Int,
    b: Int,
): (Vector[Int], Vector[Int]) =
  val rootA = find(parents, a)
  val rootB = find(parents, b)
  if rootA == rootB then (parents, sizes)
  else if sizes(rootA) < sizes(rootB) then
    (parents.updated(rootA, rootB), sizes.updated(rootB, sizes(rootB) + sizes(rootA)))
  else (parents.updated(rootB, rootA), sizes.updated(rootA, sizes(rootA) + sizes(rootB)))
end union
