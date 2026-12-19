package aoc2018.day25

/** Count how many constellations are formed by the fixed points in spacetime.
  *
  * Two points are in the same constellation if their Manhattan distance is at most 3, or if they
  * are connected by a chain of points where each adjacent pair has distance at most 3.
  */
def part1(points: Seq[Point]): Int =
  val n = points.size
  if n == 0 then 0
  else
    val parent = Array.tabulate(n)(identity)
    val rank = Array.fill(n)(0)

    def find(x: Int): Int =
      if parent(x) != x then
        parent(x) = find(parent(x))
        parent(x)
      else x

    def union(a: Int, b: Int): Unit =
      val ra = find(a)
      val rb = find(b)
      if ra != rb then
        if rank(ra) < rank(rb) then parent(ra) = rb
        else if rank(ra) > rank(rb) then parent(rb) = ra
        else
          parent(rb) = ra
          rank(ra) += 1
    end union

    for
      i <- 0 until n
      j <- (i + 1) until n if manhattan(points(i), points(j)) <= 3
    do union(i, j)

    val roots = (0 until n).iterator.map(find).toSet
    roots.size
end part1
