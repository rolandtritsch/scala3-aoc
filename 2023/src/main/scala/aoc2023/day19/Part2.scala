package aoc2023.day19

private val fullRange: RatingRange = RatingRange(1L, 4000L)

private def initialRanges: Ranges = Ranges(fullRange, fullRange, fullRange, fullRange)

private def rangeFor(ranges: Ranges, category: Category): RatingRange = category match
  case Category.X => ranges.x
  case Category.M => ranges.m
  case Category.A => ranges.a
  case Category.S => ranges.s

private def withRange(ranges: Ranges, category: Category, range: RatingRange): Ranges =
  category match
    case Category.X => ranges.copy(x = range)
    case Category.M => ranges.copy(m = range)
    case Category.A => ranges.copy(a = range)
    case Category.S => ranges.copy(s = range)
end withRange

/** Split a range into the values matching the condition and those that do not. */
private def splitRange(
    range: RatingRange,
    operator: Operator,
    threshold: Int,
): (RatingRange, RatingRange) = operator match
  case Operator.Less => (
      RatingRange(range.low, math.min(range.high, threshold.toLong - 1L)),
      RatingRange(math.max(range.low, threshold.toLong), range.high),
    )
  case Operator.Greater => (
      RatingRange(math.max(range.low, threshold.toLong + 1L), range.high),
      RatingRange(range.low, math.min(range.high, threshold.toLong)),
    )
end splitRange

private def rangeCount(ranges: Ranges): Long = ranges.x.size * ranges.m.size * ranges.a.size *
  ranges.s.size

/** Count accepted combinations reachable by following one destination. */
private def follow(
    workflows: Map[String, Workflow],
    destination: Destination,
    ranges: Ranges,
): Long = destination match
  case Destination.Accept         => rangeCount(ranges)
  case Destination.Reject         => 0L
  case Destination.Workflow(name) => countAccepted(workflows, name, ranges)
end follow

/** Apply a workflow's rules in order, splitting ranges at each condition. */
private def processRules(workflows: Map[String, Workflow], rules: Seq[Rule], ranges: Ranges): Long =
  rules match
    case Seq()        => 0L
    case rule +: rest => rule.condition match
        case None            => follow(workflows, rule.destination, ranges)
        case Some(condition) =>
          val (matching, nonMatching) = splitRange(
            rangeFor(ranges, condition.category),
            condition.operator,
            condition.threshold,
          )
          val matched =
            if matching.isEmpty then 0L
            else
              follow(workflows, rule.destination, withRange(ranges, condition.category, matching))
          val remaining =
            if nonMatching.isEmpty then 0L
            else processRules(workflows, rest, withRange(ranges, condition.category, nonMatching))
          matched + remaining
end processRules

/** Count accepted rating combinations from the named workflow. */
private def countAccepted(workflows: Map[String, Workflow], name: String, ranges: Ranges): Long =
  workflows.get(name) match
    case None           => 0L
    case Some(workflow) => processRules(workflows, workflow.rules, ranges)

/** Number of distinct rating combinations from 1..4000 accepted by the workflows. */
def part2(system: SortingSystem): Long = countAccepted(system.workflows, "in", initialRanges)
