package aoc2023.day19

import scala.annotation.tailrec

/** Whether a condition matches the given part; no condition always matches. */
private def matchesCondition(part: Part, condition: Option[Condition]): Boolean = condition match
  case None                                           => true
  case Some(Condition(category, operator, threshold)) =>
    val value = rating(part, category)
    operator match
      case Operator.Less    => value < threshold
      case Operator.Greater => value > threshold
end matchesCondition

/** Run a part from the named workflow until it is accepted or rejected. */
@tailrec
private def accepted(part: Part, workflows: Map[String, Workflow], current: String): Boolean =
  workflows.get(current) match
    case None           => false
    case Some(workflow) => workflow.rules.find(rule => matchesCondition(part, rule.condition)) match
        case None       => false
        case Some(rule) => rule.destination match
            case Destination.Accept         => true
            case Destination.Reject         => false
            case Destination.Workflow(name) => accepted(part, workflows, name)
end accepted

/** Sum of all rating values of the parts that are ultimately accepted. */
def part1(system: SortingSystem): Long = system.parts
  .withFilter(part => accepted(part, system.workflows, "in")).map(partTotal).sum
