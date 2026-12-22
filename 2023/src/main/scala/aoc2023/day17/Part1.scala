package aoc2023.day17

/** The standard crucible may turn after any step and not run four blocks straight. */
val standardRules: CrucibleRules = CrucibleRules(minStraightSteps = 1, maxStraightSteps = 3)

/** Least heat loss to reach the bottom-right block without running four blocks straight. */
def part1(heatMap: HeatMap): Option[Int] = leastHeatLoss(heatMap, standardRules)
