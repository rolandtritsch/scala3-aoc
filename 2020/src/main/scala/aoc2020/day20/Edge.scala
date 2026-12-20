package aoc2020.day20

/** One border side of a tile, read left-to-right or top-to-bottom. */
opaque type Edge = String

private[day20] def edge(value: String): Edge = value

private[day20] def edgeValue(value: Edge): String = value

/** The border read in either direction, so two tiles match when either direction agrees. */
private[day20] def canonicalEdge(value: Edge): Edge =
  val reversed = edgeValue(value).reverse
  if edgeValue(value) <= reversed then value else edge(reversed)
