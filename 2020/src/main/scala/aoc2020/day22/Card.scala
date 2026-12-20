package aoc2020.day22

/** A positive card value, unique within the starting deal. */
opaque type Card = Int

private[day22] def card(value: Int): Card = value

private[day22] def cardValue(value: Card): Int = value
