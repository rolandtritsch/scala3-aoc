package aoc2023.day17

/** The allowed next crucibles from a crucible, each paired with the heat loss of its block. */
def nextCrucibles(
    heatMap: HeatMap,
    rules: CrucibleRules,
    crucible: Crucible,
): Seq[(Crucible, Int)] = candidateHeadings(rules, crucible).flatMap { heading =>
  val straight = heading == crucible.heading
  val steps = if straight then crucible.straightSteps + 1 else 1
  val next = Crucible(step(crucible.position, heading), heading, steps)
  if contains(heatMap, next.position) then
    lossAt(heatMap, next.position).toSeq.map(loss => (next, loss))
  else Seq.empty
}
end nextCrucibles

/** Headings reachable in one move: straight while the run permits it, plus both quarter turns. */
private def candidateHeadings(rules: CrucibleRules, crucible: Crucible): Seq[Direction] =
  val straight =
    if crucible.straightSteps < rules.maxStraightSteps then Seq(crucible.heading) else Seq.empty
  val turns =
    if crucible.straightSteps >= rules.minStraightSteps then
      Seq(turnLeft(crucible.heading), turnRight(crucible.heading))
    else Seq.empty
  straight ++ turns
end candidateHeadings

/** The crucibles that can be entered directly from the top-left starting block. */
def startingCrucibles(heatMap: HeatMap): Seq[Crucible] = allDirections
  .map(direction => Crucible(step(Position(0, 0), direction), direction, 1))
  .filter(crucible => contains(heatMap, crucible.position))

/** Starting crucibles paired with the heat loss of entering their blocks. */
def startingEntries(heatMap: HeatMap): Seq[(Crucible, Int)] = startingCrucibles(heatMap)
  .flatMap(crucible => lossAt(heatMap, crucible.position).toSeq.map(loss => (crucible, loss)))
