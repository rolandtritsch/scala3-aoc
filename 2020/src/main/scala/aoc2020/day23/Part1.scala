package aoc2020.day23

/** Labels in clockwise order after cup 1 once the crab completes 100 moves. */
def part1(input: Input): Long =
  val finalCircle = (0 until 100).foldLeft(input.cups)((circle, _) => step(circle))
  digitsAfterCupOne(finalCircle)

/** One move: pick up the three cups clockwise of current, drop them after the destination, and
  * advance current to the cup clockwise of the old current. The circle's first element is current.
  */
private def step(circle: Seq[Cup]): Seq[Cup] = circle match
  case current +: rest =>
    val picked = rest.take(3)
    val remaining = current +: rest.drop(3)
    val destination = findDestination(current, picked, circle)
    val placed = placeAfter(remaining, destination, picked)
    placed.drop(1) ++ placed.take(1)
  case Seq() => circle
end step

private def findDestination(current: Cup, picked: Seq[Cup], circle: Seq[Cup]): Cup =
  val labels = circle.map(cupLabel)
  val lowest = labels.min
  val highest = labels.max
  val pickedLabels = picked.map(cupLabel).toSet

  @scala.annotation.tailrec
  def search(label: Int): Cup =
    val candidate = if label < lowest then highest else label
    if !pickedLabels.contains(candidate) then cup(candidate)
    else search(if candidate == lowest then highest else candidate - 1)

  search(cupLabel(current) - 1)
end findDestination

private def placeAfter(circle: Seq[Cup], destination: Cup, picked: Seq[Cup]): Seq[Cup] =
  val (before, fromDestination) = circle.span(_ != destination)
  fromDestination match
    case dest +: tail => before ++ (dest +: picked) ++ tail
    case Seq()        => circle

private def digitsAfterCupOne(circle: Seq[Cup]): Long =
  val (before, fromOne) = circle.span(_ != cup(1))
  val afterOne = fromOne match
    case _ +: tail => tail ++ before
    case Seq()     => Seq.empty
  afterOne.foldLeft(0L)((number, value) => number * 10 + cupLabel(value).toLong)
end digitsAfterCupOne
