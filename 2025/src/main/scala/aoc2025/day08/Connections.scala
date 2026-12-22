package aoc2025.day08

/** Every unordered pair of boxes with its squared straight-line distance, ordered by distance. */
def closestPairs(boxes: Vector[JunctionBox]): Vector[(Long, Int, Int)] = boxes.indices
  .flatMap(i => ((i + 1) until boxes.length).map(j => (squaredDistance(boxes(i), boxes(j)), i, j)))
  .toVector.sortBy { case (distance, i, j) => (distance, i, j) }

/** Squared euclidean distance between two boxes, kept in Long to avoid Int overflow. */
def squaredDistance(a: JunctionBox, b: JunctionBox): Long =
  val dx = a.x.toLong - b.x.toLong
  val dy = a.y.toLong - b.y.toLong
  val dz = a.z.toLong - b.z.toLong
  dx * dx + dy * dy + dz * dz

/** Root of `index` in the disjoint-set forest. */
@scala.annotation.tailrec
def find(parents: Vector[Int], index: Int): Int =
  val parent = parents(index)
  if parent == index then index else find(parents, parent)

/** Join the circuits of two boxes, keeping the larger circuit as the root. */
def union(parents: Vector[Int], sizes: Vector[Int], a: Int, b: Int): (Vector[Int], Vector[Int]) =
  val rootA = find(parents, a)
  val rootB = find(parents, b)
  if rootA == rootB then (parents, sizes)
  else if sizes(rootA) < sizes(rootB) then
    (parents.updated(rootA, rootB), sizes.updated(rootB, sizes(rootB) + sizes(rootA)))
  else (parents.updated(rootB, rootA), sizes.updated(rootA, sizes(rootA) + sizes(rootB)))
end union
