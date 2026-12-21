package aoc2022.day19

/** Most geodes openable in `minutes` minutes with `blueprint`.
  *
  * Searches the order in which robots are built rather than minute by minute: once the next robot
  * is chosen, building it at the earliest minute it becomes affordable dominates waiting longer.
  * `best` threads the best complete schedule found so far so an optimistic upper bound prunes any
  * state that cannot beat it.
  */
private[day19] def maxGeodes(blueprint: Blueprint, minutes: Int): Int =
  val costs =
    Seq(blueprint.oreRobot, blueprint.clayRobot, blueprint.obsidianRobot, blueprint.geodeRobot)
  val oreCap = costs.map(_.ore).max
  val clayCap = costs.map(_.clay).max
  val obsidianCap = costs.map(_.obsidian).max

  // Enough robots to afford the priciest robot of that resource every minute; extra ones are idle.
  def capFor(kind: RobotKind): Int = kind match
    case RobotKind.Ore      => oreCap
    case RobotKind.Clay     => clayCap
    case RobotKind.Obsidian => obsidianCap
    case RobotKind.Geode    => Int.MaxValue

  def search(minutesLeft: Int, stock: Stock, robots: Robots, geodes: Int, best: Int): Int =
    // Even a geode robot built every remaining minute opens at most minutesLeft*(minutesLeft-1)/2.
    val optimistic = geodes + robots.geode * minutesLeft + minutesLeft * (minutesLeft - 1) / 2
    if optimistic <= best then best
    else
      val idle = math.max(best, geodes + robots.geode * minutesLeft)
      if minutesLeft <= 1 then idle
      else
        buildOrder.foldLeft(idle) { (bestSoFar, kind) =>
          if robotCount(robots, kind) >= capFor(kind) then bestSoFar
          else
            val cost = costOf(blueprint, kind)
            waitMinutes(stock, robots, cost).fold(bestSoFar) { wait =>
              if wait + 1 >= minutesLeft then bestSoFar
              else
                val built = Stock(
                  stock.ore + wait * robots.ore - cost.ore + robots.ore,
                  stock.clay + wait * robots.clay - cost.clay + robots.clay,
                  stock.obsidian + wait * robots.obsidian - cost.obsidian + robots.obsidian,
                )
                search(
                  minutesLeft - wait - 1,
                  built,
                  addRobot(robots, kind),
                  geodes + (wait + 1) * robots.geode,
                  bestSoFar,
                )
            }
        }
  end search

  search(minutes, Stock(0, 0, 0), Robots(1, 0, 0, 0), geodes = 0, best = 0)
end maxGeodes

/** Minutes to wait until the stock covers `cost`, or None when a needed resource has no producer.
  */
private def waitMinutes(stock: Stock, robots: Robots, cost: Cost): Option[Int] =
  def needed(have: Int, rate: Int, price: Int): Option[Int] =
    if price <= have then Some(0) else Option.unless(rate <= 0)((price - have + rate - 1) / rate)

  for
    oreWait <- needed(stock.ore, robots.ore, cost.ore)
    clayWait <- needed(stock.clay, robots.clay, cost.clay)
    obsidianWait <- needed(stock.obsidian, robots.obsidian, cost.obsidian)
  yield oreWait.max(clayWait).max(obsidianWait)
end waitMinutes
