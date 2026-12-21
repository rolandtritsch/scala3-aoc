package aoc2022.day19

import aoc2022.util.AocError

/** The validated blueprints from the puzzle input. */
final case class Input(blueprints: Seq[Blueprint])
end Input

private val blueprintLine =
  """Blueprint (\d+): Each ore robot costs (\d+) ore\. Each clay robot costs (\d+) ore\. Each obsidian robot costs (\d+) ore and (\d+) clay\. Each geode robot costs (\d+) ore and (\d+) obsidian\."""
    .r

/** Parse one blueprint per line, rejecting blank lines, malformed lines, and duplicate ids. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one blueprint"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Blueprint]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          blueprints <- result
          blueprint <- parseLine(filename, line.trim, index + 1)
          _ <- validateUnique(filename, blueprints, blueprint.id, index + 1)
        yield blueprints :+ blueprint
    }.map(Input(_))
end parse

private def validateUnique(
    filename: String,
    blueprints: Seq[Blueprint],
    id: BlueprintId,
    lineNumber: Int,
): Either[AocError, Unit] =
  if blueprints.exists(_.id == id) then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: duplicate blueprint id ${blueprintIdValue(id)}")
    )
  else Right(())
end validateUnique

private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Blueprint] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: blank line"))
  else
    line match
      case blueprintLine(
          idText,
          oreRobotOre,
          clayRobotOre,
          obsidianRobotOre,
          obsidianRobotClay,
          geodeRobotOre,
          geodeRobotObsidian,
        ) =>
        for
          id <- parseBlueprintId(filename, lineNumber, idText)
          oreRobot <- parseAmount(filename, lineNumber, "ore robot ore cost", oreRobotOre)
          clayRobot <- parseAmount(filename, lineNumber, "clay robot ore cost", clayRobotOre)
          obsidianOre <-
            parseAmount(filename, lineNumber, "obsidian robot ore cost", obsidianRobotOre)
          obsidianClay <-
            parseAmount(filename, lineNumber, "obsidian robot clay cost", obsidianRobotClay)
          geodeOre <- parseAmount(filename, lineNumber, "geode robot ore cost", geodeRobotOre)
          geodeObsidian <-
            parseAmount(filename, lineNumber, "geode robot obsidian cost", geodeRobotObsidian)
        yield Blueprint(
          id,
          Cost(oreRobot, 0, 0),
          Cost(clayRobot, 0, 0),
          Cost(obsidianOre, obsidianClay, 0),
          Cost(geodeOre, 0, geodeObsidian),
        )
      case _ =>
        Left(AocError.ParseError(filename, s"line $lineNumber: malformed blueprint '$line'"))
end parseLine

private def parseAmount(
    filename: String,
    lineNumber: Int,
    label: String,
    raw: String,
): Either[AocError, Int] = raw.toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid $label '$raw'"))
end parseAmount
