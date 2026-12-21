package aoc2022.day06

/** The raw stream of characters received by the communication device. */
opaque type Datastream = String

private[day06] def datastream(value: String): Datastream = value
private[day06] def datastreamValue(stream: Datastream): String = stream
