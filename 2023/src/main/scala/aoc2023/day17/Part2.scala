package aoc2023.day17

/** Ultra crucible rules: at least four and at most ten blocks straight before turning or stopping.
  */
val ultraCrucibleRules: CrucibleRules = CrucibleRules(minStraightSteps = 4, maxStraightSteps = 10)

/** Least heat loss to reach the bottom-right block with an ultra crucible. */
def part2(heatMap: HeatMap): Option[Int] = leastHeatLoss(heatMap, ultraCrucibleRules)
