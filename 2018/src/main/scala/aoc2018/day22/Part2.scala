package aoc2018.day22

import scala.annotation.tailrec
import scala.collection.mutable

/** Tools the explorer can equip. */
enum Tool:
  case Torch, ClimbingGear, Neither

private val MoveCost = 1
private val SwitchCost = 7

/** Tools allowed in each region type. */
private val allowedTools: Map[Region, Set[Tool]] = Map(
  Region.Rocky -> Set(Tool.ClimbingGear, Tool.Torch),
  Region.Wet -> Set(Tool.ClimbingGear, Tool.Neither),
  Region.Narrow -> Set(Tool.Torch, Tool.Neither),
)

/** @return
  *   the fewest minutes to reach the target from `0,0` (starting with the torch) with the torch
  *   still equipped.
  */
def part2(scan: Scan): Int =
  val padding = 200
  val width = scan.target.x + 1 + padding
  val height = scan.target.y + 1 + padding
  val erosion = buildErosion(scan, width, height)
  shortestPath(scan.target, erosion)
end part2

/** Erosion level of every region in the rectangle from `0,0` to `width - 1, height - 1`.
  *
  * The target's geologic index is zero (as is the mouth's); all other cells follow the standard
  * product-of-neighbouring-erosion-levels rule.
  */
private def buildErosion(scan: Scan, width: Int, height: Int): Array[Array[Int]] =
  val erosion = Array.ofDim[Int](width, height)
  for
    y <- 0 until height
    x <- 0 until width
  do
    val geologicIndex =
      if (x == 0 && y == 0) || (x == scan.target.x && y == scan.target.y) then 0
      else if y == 0 then x * GeologicXFactor
      else if x == 0 then y * GeologicYFactor
      else erosion(x - 1)(y) * erosion(x)(y - 1)
    erosion(x)(y) = (geologicIndex + scan.depth) % ErosionModulus
  erosion
end buildErosion

/** Dijkstra search from `0,0` (torch) to `target` (torch). */
private def shortestPath(target: Coord, erosion: Array[Array[Int]]): Int =
  val width = erosion.length
  val height = erosion(0).length

  // Priority queue entries: (distance, x, y, toolOrdinal); reverse-ordering on distance gives min-heap
  given Ordering[(Int, Int, Int, Int)] = Ordering.by[(Int, Int, Int, Int), Int](_._1).reverse
  val pq = mutable.PriorityQueue[(Int, Int, Int, Int)]()
  val distances = mutable.Map.empty[(Int, Int, Int), Int]

  val startTool = Tool.Torch.ordinal
  distances((0, 0, startTool)) = 0
  pq.enqueue((0, 0, 0, startTool))

  @tailrec
  def loop(): Int =
    if pq.isEmpty then Int.MaxValue
    else
      val (dist, x, y, t) = pq.dequeue()
      if x == target.x && y == target.y && t == startTool then dist
      else if distances.getOrElse((x, y, t), Int.MaxValue) < dist then loop()
      else
        val currentRegion = regionFrom(erosion(x)(y))
        val currentTool = Tool.fromOrdinal(t)

        // Try moving to each adjacent cell
        val moves = List((x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1))
        for (nx, ny) <- moves do
          if nx >= 0 && ny >= 0 && nx < width && ny < height then
            val targetRegion = regionFrom(erosion(nx)(ny))
            if allowedTools(targetRegion).contains(currentTool) then
              val nd = dist + MoveCost
              if nd < distances.getOrElse((nx, ny, t), Int.MaxValue) then
                distances((nx, ny, t)) = nd
                pq.enqueue((nd, nx, ny, t))

        // Try switching to a different tool valid in the current region
        for nextTool <- allowedTools(currentRegion) if nextTool != currentTool do
          val nt = nextTool.ordinal
          val nd = dist + SwitchCost
          if nd < distances.getOrElse((x, y, nt), Int.MaxValue) then
            distances((x, y, nt)) = nd
            pq.enqueue((nd, x, y, nt))

        loop()
  end loop

  loop()
end shortestPath
