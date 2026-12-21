package aoc2023.day19

/** Where a workflow rule sends a matching part. */
enum Destination:
  case Accept
  case Reject
  case Workflow(name: String)
end Destination
