package aoc2020.day16

/** Whether every value on the ticket is accepted by at least one declared field. */
private def isValidTicket(fields: Seq[TicketField], ticket: Ticket): Boolean = ticket.values
  .forall(value => isValidForAnyField(fields, value))

/** For each ticket position, the fields that accept every value seen there on the valid tickets. */
private def candidateFields(fields: Seq[TicketField], tickets: Seq[Ticket]): Seq[Set[TicketField]] =
  tickets.foldLeft(fields.indices.map(_ => fields.toSet)) { (positions, ticket) =>
    positions.zip(ticket.values).map { (candidates, value) =>
      candidates.filter(field => field.ranges.exists(range => includes(range, value)))
    }
  }
end candidateFields

/** Pair each position with its sole remaining field, or `None` when the order is not determined.
  *
  * A position with exactly one candidate fixes that field; removing the field from every other
  * position can then single out the next one. Empty candidates contradict the rules, and a stall
  * with several candidates per position leaves the mapping ambiguous.
  */
private def resolvePositions(candidates: Seq[Set[TicketField]]): Option[Map[Int, TicketField]] =
  @scala.annotation.tailrec
  def resolve(
      pending: Seq[(Int, Set[TicketField])],
      assigned: Map[Int, TicketField],
  ): Option[Map[Int, TicketField]] =
    if pending.isEmpty then Some(assigned)
    else if pending.exists((_, options) => options.isEmpty) then None
    else
      pending.find((_, options) => options.size == 1)
        .map((position, options) => (position, options.toSeq)) match
        case Some((position, Seq(field))) =>
          val remaining = pending
            .collect { case (index, choices) if index != position => (index, choices - field) }
          resolve(remaining, assigned.updated(position, field))
        case _ => None
  end resolve
  val numbered = candidates.zipWithIndex.map((options, index) => (index, options))
  resolve(numbered, Map.empty)
end resolvePositions

/** Product of the values on your ticket at positions assigned to fields named `departure...`. */
private def departureProduct(yourTicket: Ticket, assignment: Map[Int, TicketField]): Option[Long] =
  val positions = assignment.toSeq
    .collect { case (position, field) if field.name.startsWith("departure") => position }
  // Parsing validated that your ticket's width matches the field count, so each position exists.
  val values = positions.flatMap(position => yourTicket.values.drop(position).headOption)
  Option.unless(positions.isEmpty || values.size != positions.size)(values.foldLeft(1L)(
    (product, value) => product * value.toLong
  ))
end departureProduct

/** Multiply the six `departure` fields on your ticket once the field order is resolved. */
def part2(input: Input): Option[Long] =
  val validTickets = input.nearbyTickets.filter(ticket => isValidTicket(input.fields, ticket))
  for
    assigned <- resolvePositions(candidateFields(input.fields, validTickets))
    product <- departureProduct(input.yourTicket, assigned)
  yield product
end part2
