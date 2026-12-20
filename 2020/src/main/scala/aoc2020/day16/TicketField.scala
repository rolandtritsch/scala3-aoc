package aoc2020.day16

/** One named ticket field and the inclusive ranges of values it accepts. */
final case class TicketField(name: String, ranges: Seq[InclusiveRange])

/** Whether at least one declared field accepts the given value. */
def isValidForAnyField(fields: Seq[TicketField], value: Int): Boolean = fields
  .exists(field => field.ranges.exists(range => includes(range, value)))
