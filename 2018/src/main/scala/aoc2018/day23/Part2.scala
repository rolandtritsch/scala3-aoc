package aoc2018.day23

import scala.annotation.tailrec
import scala.collection.mutable.PriorityQueue

/** Minimum Manhattan distance from any point in `cube` to a nanobot. */
private def minDistToBot(cube: Cube, bot: Nanobot): Int =
  val dx = if bot.x < cube.x then cube.x - bot.x else if bot.x > cube.x2 then bot.x - cube.x2 else 0
  val dy = if bot.y < cube.y then cube.y - bot.y else if bot.y > cube.y2 then bot.y - cube.y2 else 0
  val dz = if bot.z < cube.z then cube.z - bot.z else if bot.z > cube.z2 then bot.z - cube.z2 else 0
  dx + dy + dz

/** Upper bound on how many nanobots can be in range of any point inside `cube`. */
private def maxPossible(cube: Cube, bots: Seq[Nanobot]): Int = bots.count: bot =>
  minDistToBot(cube, bot) <= bot.r

/** Actual number of nanobots in range of a specific point. */
private def countInRange(point: (Int, Int, Int), bots: Seq[Nanobot]): Int =
  val (px, py, pz) = point
  bots.count: bot =>
    math.abs(bot.x - px) + math.abs(bot.y - py) + math.abs(bot.z - pz) <= bot.r

/** Manhattan distance from (0,0,0). */
private def distToOrigin(x: Int, y: Int, z: Int): Int = math.abs(x) + math.abs(y) + math.abs(z)

/** Split `cube` into 8 equal octants. */
private def subdivide(cube: Cube): Seq[Cube] =
  val s = cube.size / 2
  if s < 1 then Seq.empty
  else
    for
      dx <- Seq(0, s)
      dy <- Seq(0, s)
      dz <- Seq(0, s)
    yield Cube(cube.x + dx, cube.y + dy, cube.z + dz, s)
  end if
end subdivide

/** @return
  *   the shortest Manhattan distance to (0,0,0) among the coordinates that are in range of the
  *   largest number of nanobots.
  */
def part2(bots: Seq[Nanobot]): Int =
  if bots.isEmpty then 0
  else
    val minX = bots.minBy(_.x).x
    val maxX = bots.maxBy(_.x).x
    val minY = bots.minBy(_.y).y
    val maxY = bots.maxBy(_.y).y
    val minZ = bots.minBy(_.z).z
    val maxZ = bots.maxBy(_.z).z

    // Initial cube: smallest power of 2 that covers the bounding box and includes origin.
    val extent = Seq(
      maxX - minX,
      maxY - minY,
      maxZ - minZ,
      math.abs(minX),
      math.abs(minY),
      math.abs(minZ),
      math.abs(maxX),
      math.abs(maxY),
      math.abs(maxZ),
    ).max
    val initSize = Iterator.iterate(1)(_ * 2).dropWhile(_ <= extent).next()

    // Compute low corner that includes all bot positions and (0,0,0).
    val lowX = Seq(minX, 0, maxX + 1 - initSize).min
    val lowY = Seq(minY, 0, maxY + 1 - initSize).min
    val lowZ = Seq(minZ, 0, maxZ + 1 - initSize).min

    val initCube = Cube(lowX, lowY, lowZ, initSize)

    given ord: Ordering[ScoredCube] with
      // Max-heap: higher possible first, then smaller dist, then smaller size.
      def compare(a: ScoredCube, b: ScoredCube): Int =
        val c = a.possible.compare(b.possible)
        if c != 0 then c
        else
          val d = b.dist.compare(a.dist) // negated: smaller dist first
          if d != 0 then d else b.cube.size.compare(a.cube.size) // negated: smaller size first
      end compare
    end ord

    @tailrec
    def search(pq: PriorityQueue[ScoredCube], bestCount: Int, bestDist: Int): Int =
      if pq.isEmpty then bestDist
      else
        val sc = pq.dequeue()
        if sc.possible < bestCount then bestDist
        else if sc.cube.size == 1 then
          val count = countInRange((sc.cube.x, sc.cube.y, sc.cube.z), bots)
          val dist = sc.dist
          if count > bestCount then search(pq, count, dist)
          else if count == bestCount && dist < bestDist then search(pq, count, dist)
          else search(pq, bestCount, bestDist)
        else
          val subCubes = subdivide(sc.cube)
          subCubes.foreach: c =>
            val p = maxPossible(c, bots)
            if p >= bestCount then
              val d = distToOrigin(c.x, c.y, c.z)
              pq.enqueue(ScoredCube(c, p, d))
            else ()
          search(pq, bestCount, bestDist)
      end if
    end search

    val initScored = ScoredCube(
      initCube,
      maxPossible(initCube, bots),
      distToOrigin(initCube.x, initCube.y, initCube.z),
    )
    val pq = PriorityQueue[ScoredCube](initScored)
    search(pq, 0, Int.MaxValue)
end part2
