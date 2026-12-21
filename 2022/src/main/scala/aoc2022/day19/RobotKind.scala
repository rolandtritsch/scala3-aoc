package aoc2022.day19

/** The four robot kinds a blueprint can build. */
enum RobotKind:
  case Ore, Clay, Obsidian, Geode
end RobotKind

/** Kinds in search order; geode robots first raises the pruning bound early. */
private[day19] val buildOrder: Seq[RobotKind] =
  Seq(RobotKind.Geode, RobotKind.Obsidian, RobotKind.Clay, RobotKind.Ore)

/** What one robot of `kind` costs under `blueprint`. */
private[day19] def costOf(blueprint: Blueprint, kind: RobotKind): Cost = kind match
  case RobotKind.Ore      => blueprint.oreRobot
  case RobotKind.Clay     => blueprint.clayRobot
  case RobotKind.Obsidian => blueprint.obsidianRobot
  case RobotKind.Geode    => blueprint.geodeRobot

/** How many robots of `kind` are currently owned. */
private[day19] def robotCount(robots: Robots, kind: RobotKind): Int = kind match
  case RobotKind.Ore      => robots.ore
  case RobotKind.Clay     => robots.clay
  case RobotKind.Obsidian => robots.obsidian
  case RobotKind.Geode    => robots.geode

/** Robots with one more robot of `kind` added. */
private[day19] def addRobot(robots: Robots, kind: RobotKind): Robots = kind match
  case RobotKind.Ore      => robots.copy(ore = robots.ore + 1)
  case RobotKind.Clay     => robots.copy(clay = robots.clay + 1)
  case RobotKind.Obsidian => robots.copy(obsidian = robots.obsidian + 1)
  case RobotKind.Geode    => robots.copy(geode = robots.geode + 1)
