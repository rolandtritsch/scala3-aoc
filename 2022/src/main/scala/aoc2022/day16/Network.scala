package aoc2022.day16

/** The pressure valves worth opening, with the travel distance between every pair and from the
  * start valve to each of them. Unreachable pairs stay `None`.
  *
  * A `Vector` is used because a target is addressed by its index in this sorted list.
  */
private[day16] final case class Network(
    flows: Vector[Int],
    startDistances: Vector[Option[Int]],
    distances: Vector[Vector[Option[Int]]],
)
end Network

/** Position value for a state that has not left the start valve yet. */
private[day16] def startPosition(network: Network): Int = network.flows.size

/** Build the distance network over every valve with a positive flow rate, ordered by name. */
private[day16] def networkOf(input: Input): Network =
  val targets = input.valves.values.filter(_.flowRate > 0).toVector
    .sortBy(valve => valveNameValue(valve.name))
  val fromStart = shortestDistances(input, startValve)
  val startDistances = targets.map(target => fromStart.get(target.name))
  val distances = targets.map { target =>
    val fromTarget = shortestDistances(input, target.name)
    targets.map(next => fromTarget.get(next.name))
  }
  Network(targets.map(_.flowRate), startDistances, distances)
end networkOf

/** Shortest tunnel distance from a state's position to `target`, if reachable. */
private[day16] def distanceTo(network: Network, position: Int, target: Int): Option[Int] =
  if position == startPosition(network) then network.startDistances(target)
  else network.distances(position)(target)
