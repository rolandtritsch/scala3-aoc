package aoc2019.day06

/** Compute the total number of direct and indirect orbits in the map. For each object, its orbit
  * count is its distance from COM (direct + indirect). The total is the sum of all distances.
  */
def part1(input: OrbitMap): Int =
  @scala.annotation.tailrec
  def walk(obj: String, depth: Int): Int = input.parent.get(obj) match
    case None       => depth
    case Some(next) => walk(next, depth + 1)

  input.objects.toList.map(walk(_, 0)).sum
end part1
