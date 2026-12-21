package aoc2022.day19

/** One robot factory blueprint: its id and what one robot of each kind costs. */
final case class Blueprint(
    id: BlueprintId,
    oreRobot: Cost,
    clayRobot: Cost,
    obsidianRobot: Cost,
    geodeRobot: Cost,
)
end Blueprint
