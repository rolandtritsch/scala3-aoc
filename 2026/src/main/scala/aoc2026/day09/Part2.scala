package aoc2026.day09

import scala.annotation.tailrec

import aoc2026.util.AocError

/** The trace shapes in bit-index order. */
private val shapeOrder: Vector[TraceShape] = Vector(
  TraceShape.Vertical,
  TraceShape.Horizontal,
  TraceShape.CornerDownRight,
  TraceShape.CornerDownLeft,
  TraceShape.CornerUpRight,
  TraceShape.CornerUpLeft,
)

/** The four grid directions in bit-index order; opposite directions differ by two. */
private val directionOrder: Vector[Direction] =
  Vector(Direction.Up, Direction.Left, Direction.Down, Direction.Right)

/** Bit set of the directions one shape connects in. */
private val connectionBits: Vector[Int] = shapeOrder.map(shape =>
  directionOrder.indices.foldLeft(0)((bits, direction) =>
    if connects(shape, directionOrder(direction)) then bits | (1 << direction) else bits
  )
)

/** Whether a shape connects in each direction. */
private val shapeConnections: Vector[Vector[Boolean]] = connectionBits
  .map(bits => directionOrder.indices.map(direction => (bits & (1 << direction)) != 0).toVector)

/** Directions in which at least one shape of a domain mask connects. */
private val canConnectTable: Vector[Int] = Vector.tabulate(64)(mask =>
  shapeOrder.indices.filter(shape => (mask & (1 << shape)) != 0)
    .foldLeft(0)((bits, shape) => bits | connectionBits(shape))
)

/** Directions in which at least one shape of a domain mask does not connect. */
private val canSkipTable: Vector[Int] = Vector.tabulate(64)(mask =>
  shapeOrder.indices.filter(shape => (mask & (1 << shape)) != 0)
    .foldLeft(0)((bits, shape) => bits | (~connectionBits(shape) & 0xf))
)

/** Directions in which every shape of a domain mask connects. */
private val forcedOnTable: Vector[Int] = Vector.tabulate(64)(mask =>
  shapeOrder.indices.filter(shape => (mask & (1 << shape)) != 0)
    .foldLeft(0xf)((bits, shape) => bits & connectionBits(shape))
)

/** Bit mask of the still-possible trace shapes at every board position. */
private type Domains = Vector[Int]

/** Total print time of a fully repaired board that forms one closed loop. */
def part2(board: Board): Either[AocError, Long] =
  for
    possibilities <- deduce(board)
    domains <- findLoop(board, possibilities)
  yield completedTime(domains, buildMesh(board).positions)

/** Wire every non-obstruction cell into a grid graph with directional neighbours. */
private def buildMesh(board: Board): LoopMesh =
  val positions = board.rows.zipWithIndex.flatMap { (row, rowIndex) =>
    row.zipWithIndex.collect {
      case (cell, columnIndex) if cell != Cell.Obstruction => (rowIndex, columnIndex)
    }
  }
  val indexOf = positions.zipWithIndex.map((position, index) => position -> index).toMap
  val neighbours = positions.map { (row, column) =>
    directionOrder.map { direction =>
      val (deltaRow, deltaColumn) = offset(direction)
      indexOf.getOrElse((row + deltaRow, column + deltaColumn), -1)
    }
  }
  LoopMesh(positions, neighbours)
end buildMesh

/** Translate deduced shape possibilities into per-cell domain bit masks. */
private def initialDomains(possibilities: Possibilities, positions: Vector[(Int, Int)]): Domains =
  positions.map { (row, column) =>
    possibilities(row)(column) match
      case None         => 0
      case Some(shapes) => shapes
          .foldLeft(0)((mask, shape) => mask | (1 << shapeOrder.indexOf(shape)))
  }
end initialDomains

/** Search for a repair whose trace graph is one closed loop covering every cell. */
private def findLoop(board: Board, possibilities: Possibilities): Either[AocError, Domains] =
  val mesh = buildMesh(board)
  val domains = initialDomains(possibilities, mesh.positions)
  propagate(domains, mesh.positions.indices.toList, mesh) match
    case Some(candidate) if !hasPrematureCycle(candidate, mesh) =>
      search(candidate, mesh)
        .toRight(AocError.ValidationError("no single closed loop can be formed on the mainboard"))
    case _ => Left(AocError.ValidationError("no single closed loop can be formed on the mainboard"))
end findLoop

/** Iterate arc consistency from the seeds until every domain is stable. */
private def propagate(domains: Domains, seeds: List[Int], mesh: LoopMesh): Option[Domains] =
  val current = domains.toArray
  val inQueue = Array.fill(current.length)(false)
  val queue = seeds.foldLeft(List.empty[Int]) { (pending, index) =>
    if index >= 0 && index < current.length && !inQueue(index) then
      inQueue(index) = true
      index :: pending
    else pending
  }
  drain(queue, current, inQueue, mesh).map(_.toVector)
end propagate

/** Process the propagation worklist until it is empty or a domain becomes empty. */
@tailrec
private def drain(
    queue: List[Int],
    current: Array[Int],
    inQueue: Array[Boolean],
    mesh: LoopMesh,
): Option[Array[Int]] = queue match
  case Nil           => Some(current)
  case index :: rest =>
    inQueue(index) = false
    val existing = current(index)
    val revised = reviseMask(existing, index, current, mesh)
    if revised == 0 then None
    else if revised == existing then drain(rest, current, inQueue, mesh)
    else
      current(index) = revised
      val pending = mesh.neighbours(index).foldLeft(rest) { (acc, neighbour) =>
        if neighbour >= 0 && !inQueue(neighbour) then
          inQueue(neighbour) = true
          neighbour :: acc
        else acc
      }
      drain(pending, current, inQueue, mesh)
end drain

/** Keep only the shapes of a cell that agree with all of its neighbours. */
private def reviseMask(mask: Int, index: Int, dom: Array[Int], mesh: LoopMesh): Int = shapeOrder
  .indices.filter(shape => (mask & (1 << shape)) != 0 && shapeFits(shape, index, dom, mesh))
  .foldLeft(0)((acc, shape) => acc | (1 << shape))

/** Whether a shape agrees with the possibilities across all four edges of a cell. */
private def shapeFits(shape: Int, index: Int, dom: Array[Int], mesh: LoopMesh): Boolean =
  directionOrder.indices.forall { direction =>
    val neighbour = mesh.neighbours(index)(direction)
    val connect = shapeConnections(shape)(direction)
    if neighbour < 0 then !connect
    else
      val oppositeBit = 1 << ((direction + 2) % 4)
      val neighbourMask = dom(neighbour)
      if connect then (canConnectTable(neighbourMask) & oppositeBit) != 0
      else (canSkipTable(neighbourMask) & oppositeBit) != 0
  }
end shapeFits

/** Whether forced trace edges already close a loop that misses some cell. */
private def hasPrematureCycle(domains: Domains, mesh: LoopMesh): Boolean =
  val count = domains.length
  val parent = Array.tabulate(count)(identity)
  val sizes = Array.fill(count)(1)
  val forced = domains.map(forcedOnTable)

  @tailrec
  def findRoot(index: Int): Int =
    if parent(index) == index then index
    else
      parent(index) = parent(parent(index))
      findRoot(parent(index))

  @tailrec
  def checkDirections(index: Int, directions: List[Int]): Boolean = directions match
    case Nil               => false
    case direction :: rest =>
      val neighbour =
        if (forced(index) & (1 << direction)) != 0 then mesh.neighbours(index)(direction) else -1
      if neighbour < 0 then checkDirections(index, rest)
      else
        val rootA = findRoot(index)
        val rootB = findRoot(neighbour)
        if rootA == rootB then sizes(rootA) != count
        else
          val (large, small) =
            if sizes(rootA) >= sizes(rootB) then (rootA, rootB) else (rootB, rootA)
          parent(small) = large
          sizes(large) = sizes(large) + sizes(small)
          checkDirections(index, rest)
  end checkDirections

  @tailrec
  def checkVertex(index: Int): Boolean =
    if index >= count then false
    else if checkDirections(index, List(2, 3)) then true
    else checkVertex(index + 1)

  checkVertex(0)
end hasPrematureCycle

/** Try every remaining shape of the most constrained cell in turn. */
private def search(domains: Domains, mesh: LoopMesh): Option[Domains] =
  val ambiguous = domains.indices.filter(index => Integer.bitCount(domains(index)) > 1)
  if ambiguous.isEmpty then Option.when(singleLoop(domains, mesh))(domains)
  else
    val index = ambiguous.minBy(cell => Integer.bitCount(domains(cell)))
    val shapes = shapeOrder.indices.filter(shape => (domains(index) & (1 << shape)) != 0).toList
    attemptShapes(shapes, index, domains, mesh)
end search

/** Attempt the candidate shapes of one cell, propagating and recursing on each. */
private def attemptShapes(
    shapes: List[Int],
    index: Int,
    domains: Domains,
    mesh: LoopMesh,
): Option[Domains] = shapes match
  case Nil           => None
  case shape :: rest =>
    val affected = index :: mesh.neighbours(index).filter(_ >= 0).toList
    val attempt =
      for
        propagated <- propagate(domains.updated(index, 1 << shape), affected, mesh)
        if !hasPrematureCycle(propagated, mesh)
        solved <- search(propagated, mesh)
      yield solved
    if attempt.isDefined then attempt else attemptShapes(rest, index, domains, mesh)
end attemptShapes

/** Whether all completed trace edges form one connected circuit. */
private def singleLoop(domains: Domains, mesh: LoopMesh): Boolean =
  val count = domains.length
  if count == 0 then false
  else
    val parent = Array.tabulate(count)(identity)

    @tailrec
    def findRoot(index: Int): Int =
      if parent(index) == index then index
      else
        parent(index) = parent(parent(index))
        findRoot(parent(index))

    for
      index <- domains.indices
      direction <- List(2, 3) if (forcedOnTable(domains(index)) & (1 << direction)) != 0
      neighbour = mesh.neighbours(index)(direction) if neighbour >= 0
    do
      val rootA = findRoot(index)
      val rootB = findRoot(neighbour)
      if rootA != rootB then parent(rootB) = rootA
    (1 until count).forall(index => findRoot(index) == findRoot(0))
end singleLoop

/** Sum the print time of every repaired trace cell. */
private def completedTime(domains: Domains, positions: Vector[(Int, Int)]): Long = domains
  .zip(positions).collect {
    case (mask, (row, column)) if Integer.bitCount(mask) == 1 =>
      val shape = shapeOrder(Integer.numberOfTrailingZeros(mask))
      baseTime(shape) * (1L + row.toLong + 1000L * column.toLong)
  }.sum
end completedTime
