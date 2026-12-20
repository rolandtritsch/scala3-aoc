package aoc2019.day18

import scala.annotation.tailrec

/** Minimum steps to collect all keys.
  *
  * Uses BFS to compute distances between all pairs of points of interest (entrance + keys),
  * tracking which doors are on each path. Then uses DP over key bitmasks to find the shortest path
  * that visits all keys.
  */
def part1(data: MapData): Int =

  val MapData(grid, entrance, keys, doors) = data
  val height = grid.length
  val width = grid.head.length
  val gridArr = grid.toArray

  // Assign each key a bit position
  val sortedKeys = keys.keys.toSeq.sorted
  val keyCount = sortedKeys.size
  val keyToBit: Map[Char, Int] = sortedKeys.zipWithIndex.toMap
  val doorToBit: Map[Char, Int] = doors.keys.map(d => d -> keyToBit(d.toLower)).toMap

  // All points of interest: entrance (index 0) + keys (indices 1..keyCount)
  val points: Seq[Pos] = entrance +: sortedKeys.map(keys(_))
  val pointCount = keyCount + 1

  val dirs = Seq((0, -1), (0, 1), (-1, 0), (1, 0))

  // BFS from a single source to compute distances and doors needed
  def bfsFromSource(sx: Int, sy: Int): (Array[Int], Array[Int]) =
    val dist = Array.fill(height * width)(Int.MaxValue / 2)
    val doorsMask = Array.fill(height * width)(0)
    val queue = new java.util.ArrayDeque[Int]()
    val startIdx = sy * width + sx
    dist(startIdx) = 0
    queue.addLast(startIdx)

    @tailrec
    def loop(): Unit =
      if queue.isEmpty then ()
      else
        val idx = queue.pollFirst()
        val x = idx % width
        val y = idx / width
        val curDist = dist(idx)
        val curMask = doorsMask(idx)

        dirs.foreach { (dx, dy) =>
          val nx = x + dx
          val ny = y + dy
          if nx >= 0 && nx < width && ny >= 0 && ny < height then
            val ch = gridArr(ny)(nx)
            if ch != '#' then
              val nIdx = ny * width + nx
              if dist(nIdx) > curDist + 1 then
                dist(nIdx) = curDist + 1
                val newMask =
                  if ch >= 'A' && ch <= 'Z' then curMask | (1 << doorToBit(ch)) else curMask
                doorsMask(nIdx) = newMask
                queue.addLast(nIdx)
        }
        loop()
    end loop

    loop()
    (dist, doorsMask)
  end bfsFromSource

  // Precompute distance and doors-mask for each pair of points of interest
  val pairDist = Array.ofDim[Int](pointCount, pointCount)
  val pairDoors = Array.ofDim[Int](pointCount, pointCount)

  for i <- 0 until pointCount do
    val (distArr, doorsArr) = bfsFromSource(points(i).x, points(i).y)
    for j <- 0 until pointCount if i != j do
      val p = points(j)
      val idx = p.y * width + p.x
      pairDist(i)(j) = distArr(idx)
      pairDoors(i)(j) = doorsArr(idx)

  // DP over bitmasks
  val maxMask = 1 << keyCount
  val INF = Int.MaxValue / 2
  val dp = scala.collection.mutable.HashMap[Int, scala.collection.mutable.HashMap[Int, Int]]()

  // Initialize: from entrance (index 0) to each key
  for i <- 0 until keyCount do
    val dist = pairDist(0)(i + 1)
    if dist < INF then
      val inner = scala.collection.mutable.HashMap[Int, Int]()
      inner(i) = dist
      dp(1 << i) = inner

  // Fill DP - iterate over masks in increasing order
  for mask <- 1 until maxMask do
    dp.get(mask).foreach { lastMap =>
      for (last, cur) <- lastMap do
        for next <- 0 until keyCount if (mask & (1 << next)) == 0 do
          val dist = pairDist(last + 1)(next + 1)
          val needed = pairDoors(last + 1)(next + 1)
          if dist < INF && (mask & needed) == needed then
            val newMask = mask | (1 << next)
            val candidate = cur + dist
            val newMap = dp
              .getOrElseUpdate(newMask, scala.collection.mutable.HashMap.empty[Int, Int])
            if !newMap.contains(next) || candidate < newMap(next) then newMap(next) = candidate
    }

  val allMask = maxMask - 1
  dp.get(allMask).map(_.values.min).getOrElse(INF)
end part1
