package aoc2024.day23

/** Count sets of three mutually connected computers that include a name starting with `t`. */
def part1(network: Network): Int =
  val triangles =
    for
      (first, firstNeighbors) <- network.neighbors.toSeq
      second <- firstNeighbors.toSeq.filter(computer => first.name < computer.name)
      third <- firstNeighbors.toSeq.filter(computer => second.name < computer.name)
      if connected(network, second, third)
    yield Seq(first, second, third)
  triangles.count(_.exists(_.name.startsWith("t")))
end part1
