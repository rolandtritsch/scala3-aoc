package aoc2024.day23

/** The LAN party password: the largest set of mutually connected computers, sorted by name. */
def part2(network: Network): String = largestClique(network).toSeq.map(_.name).sorted.mkString(",")

/** The largest set of computers that are all connected to each other (a maximum clique). */
def largestClique(network: Network): Set[Computer] = maximalCliques(network).maxByOption(_.size)
  .getOrElse(Set.empty)

/** All maximal cliques of the network, enumerated with Bron–Kerbosch and pivoting. */
private def maximalCliques(network: Network): Seq[Set[Computer]] =
  def expand(
      clique: Set[Computer],
      candidates: Set[Computer],
      excluded: Set[Computer],
  ): Seq[Set[Computer]] =
    if candidates.isEmpty && excluded.isEmpty then Seq(clique)
    else
      val pivotNeighbors = pivot(network, candidates, excluded)
        .fold(Set.empty[Computer])(computer => neighborsOf(network, computer))
      // Any maximal clique extending `clique` holds a computer outside the pivot's neighborhood,
      // so branching on that difference alone still visits every maximal clique.
      (candidates -- pivotNeighbors).foldLeft((candidates, excluded, Vector.empty[Set[Computer]])) {
        case ((remaining, seen, cliques), vertex) =>
          val adjacent = neighborsOf(network, vertex)
          val extended =
            expand(clique + vertex, remaining.intersect(adjacent), seen.intersect(adjacent))
          (remaining - vertex, seen + vertex, cliques ++ extended)
      }._3
  end expand
  expand(Set.empty, network.neighbors.keySet, Set.empty)
end maximalCliques

/** Directly connected peers of a computer, empty when the network never mentions it. */
private def neighborsOf(network: Network, computer: Computer): Set[Computer] = network.neighbors
  .getOrElse(computer, Set.empty)

/** The computer in `candidates` or `excluded` whose neighborhood covers the most candidates. */
private def pivot(
    network: Network,
    candidates: Set[Computer],
    excluded: Set[Computer],
): Option[Computer] = (candidates ++ excluded)
  .maxByOption(computer => neighborsOf(network, computer).count(candidates.contains))
end pivot
