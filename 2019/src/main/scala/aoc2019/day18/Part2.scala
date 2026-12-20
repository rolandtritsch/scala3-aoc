package aoc2019.day18

import scala.annotation.tailrec
import scala.collection.mutable

/** Directions of orthogonal movement on the map. */
private val directions: Vector[(Int, Int)] = Vector((0, -1), (0, 1), (-1, 0), (1, 0))

/** Travel table for one robot over its reachable keys.
  *
  * `distance(a)(j)` is the number of steps from point `a` (0 = entrance, `j + 1` = key `j`) to key
  * `j`; `requiredKeys(a)(j)` is the mask of keys needed to open the doors on that path.
  */
final case class RobotPlan(
    keys: Vector[Char],
    keyBits: Vector[Int],
    distance: Vector[Vector[Int]],
    requiredKeys: Vector[Vector[Int]],
)

/** Search state for the four robots.
  *
  * Positions are packed five bits per robot (0 = entrance, `j + 1` = key `j`) to keep the Dijkstra
  * frontier compact.
  */
final case class SearchState(mask: Int, positions: Int)

private val PositionBits: Int = 5
private val PositionMask: Int = 0x1f

private val CostOrdering: Ordering[(Int, SearchState)] = Ordering.by[(Int, SearchState), Int](_._1)
  .reverse

private def positionOf(state: SearchState, robot: Int): Int =
  (state.positions >> (robot * PositionBits)) & PositionMask

private def moved(state: SearchState, robot: Int, newPos: Int, newMask: Int): SearchState =
  val shift = robot * PositionBits
  val field = PositionMask << shift
  val positions = (state.positions & ~field) | (newPos << shift)
  SearchState(newMask, positions)

private def positionsOf(rows: Vector[Array[Char]], target: Char): Vector[Pos] = rows.zipWithIndex
  .flatMap((row, y) => row.zipWithIndex.collect { case (ch, x) if ch == target => Pos(x, y) })
  .toVector

/** Replace the single entrance's 3x3 neighbourhood with the four-vault layout. */
private def splitMap(grid: Seq[String]): (Vector[Array[Char]], Vector[Pos]) =
  val rows = grid.toVector.map(_.toCharArray)
  positionsOf(rows, '@') match
    case Vector(center) =>
      for dy <- -1 to 1 do
        for dx <- -1 to 1 do
          val value = if math.abs(dx) == 1 && math.abs(dy) == 1 then '@' else '#'
          rows(center.y + dy)(center.x + dx) = value
      val entrances = Vector(
        Pos(center.x - 1, center.y - 1),
        Pos(center.x + 1, center.y - 1),
        Pos(center.x - 1, center.y + 1),
        Pos(center.x + 1, center.y + 1),
      )
      (rows, entrances)
    case many => (rows, many)
end splitMap

/** BFS over passable cells.
  *
  * The vault maps are mazes whose passable cells form trees, so the path between any two points is
  * unique; BFS therefore yields both the distance and the exact set of doors on that path.
  */
private def bfs(
    rows: Vector[Array[Char]],
    width: Int,
    height: Int,
    source: Pos,
    keyBit: Map[Char, Int],
): (Array[Int], Array[Int]) =
  val dist = Array.fill(height * width)(-1)
  val doors = Array.fill(height * width)(0)
  val queue = new java.util.ArrayDeque[Int]()
  val start = source.y * width + source.x
  dist(start) = 0
  queue.addLast(start)

  @tailrec
  def loop(): Unit =
    if queue.isEmpty then ()
    else
      val idx = queue.pollFirst()
      val x = idx % width
      val y = idx / width
      val nextDist = dist(idx) + 1
      val currentDoors = doors(idx)
      directions.foreach { (dx, dy) =>
        val nx = x + dx
        val ny = y + dy
        if nx >= 0 && nx < width && ny >= 0 && ny < height then
          val nIdx = ny * width + nx
          val ch = rows(ny)(nx)
          if ch != '#' && dist(nIdx) == -1 then
            dist(nIdx) = nextDist
            doors(nIdx) =
              if ch >= 'A' && ch <= 'Z' then currentDoors | keyBit(ch.toLower) else currentDoors
            queue.addLast(nIdx)
      }
      loop()
  end loop

  loop()
  (dist, doors)
end bfs

private def buildPlan(
    rows: Vector[Array[Char]],
    width: Int,
    height: Int,
    entrance: Pos,
    keyChars: Vector[Char],
    keyPositions: Map[Char, Pos],
    keyBit: Map[Char, Int],
): RobotPlan =
  val points = entrance +: keyChars.map(keyPositions(_))
  val distances = Vector.newBuilder[Vector[Int]]
  val required = Vector.newBuilder[Vector[Int]]
  points.foreach { point =>
    val (distArr, doorArr) = bfs(rows, width, height, point, keyBit)
    val ds = keyChars.map { c =>
      val p = keyPositions(c)
      distArr(p.y * width + p.x)
    }
    val ms = keyChars.map { c =>
      val p = keyPositions(c)
      doorArr(p.y * width + p.x)
    }
    distances += ds.toVector
    required += ms.toVector
  }
  RobotPlan(keyChars, keyChars.map(keyBit(_)), distances.result(), required.result())
end buildPlan

/** Dijkstra over (collected keys, robot positions), relaxing one robot one key at a time. */
private def shortestPath(plans: Vector[RobotPlan], fullMask: Int): Int =
  val start = SearchState(0, 0)
  val best = mutable.HashMap(start -> 0)
  val queue = mutable.PriorityQueue.empty[(Int, SearchState)](using CostOrdering)
  queue.enqueue((0, start))

  def relax(next: SearchState, nextCost: Int): Unit = best.get(next) match
    case Some(existing) if existing <= nextCost => ()
    case _                                      =>
      best(next) = nextCost
      queue.enqueue((nextCost, next))

  @tailrec
  def loop(): Int =
    if queue.isEmpty then -1
    else
      val (cost, state) = queue.dequeue()
      if !best.get(state).contains(cost) then loop()
      else if state.mask == fullMask then cost
      else
        for robot <- plans.indices do
          val plan = plans(robot)
          val pos = positionOf(state, robot)
          val distances = plan.distance(pos)
          val required = plan.requiredKeys(pos)
          for j <- plan.keyBits.indices do
            val bit = plan.keyBits(j)
            if (state.mask & bit) == 0 && (required(j) & state.mask) == required(j) then
              val nextState = moved(state, robot, j + 1, state.mask | bit)
              relax(nextState, cost + distances(j))
        loop()
  end loop

  loop()
end shortestPath

/** Minimum total steps for four robots to collect all keys. */
def part2(data: MapData): Int =
  val allKeys = data.keys.keys.toVector.sorted
  val keyBit = allKeys.zipWithIndex.map((c, i) => c -> (1 << i)).toMap
  val (rows, entrances) = splitMap(data.grid)
  val width = rows.head.length
  val height = rows.length
  val keyPositions = data.keys
  val assignedKeys = entrances.map { entrance =>
    val (distArr, _) = bfs(rows, width, height, entrance, keyBit)
    allKeys.filter { c =>
      val p = keyPositions(c)
      distArr(p.y * width + p.x) >= 0
    }.toVector
  }
  val plans = entrances.zip(assignedKeys).map { (entrance, keyChars) =>
    buildPlan(rows, width, height, entrance, keyChars, keyPositions, keyBit)
  }
  val fullMask = (1 << allKeys.size) - 1
  shortestPath(plans, fullMask)
end part2
