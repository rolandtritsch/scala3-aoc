package aoc2020.day20

/** Product of the IDs of the four corner tiles.
  *
  * A tile is a corner when exactly two of its four borders occur on no other tile; the other two
  * borders must each touch a neighbour in the assembled image.
  */
def part1(input: Input): Long =
  val tilesByEdge = input.tiles.foldLeft(Map.empty[Edge, Set[TileId]]) { (owners, tile) =>
    tileEdges(tile).foldLeft(owners) { (updated, side) =>
      val key = canonicalEdge(side)
      updated.updated(key, updated.getOrElse(key, Set.empty) + tile.id)
    }
  }
  input.tiles.withFilter(tile => unsharedEdgeCount(tile, tilesByEdge) == 2)
    .map(tile => tileIdValue(tile.id).toLong).foldLeft(1L)(_ * _)
end part1

private def unsharedEdgeCount(tile: Tile, tilesByEdge: Map[Edge, Set[TileId]]): Int =
  tileEdges(tile).count { side =>
    val owners = tilesByEdge.getOrElse(canonicalEdge(side), Set.empty)
    !owners.exists(owner => owner != tile.id)
  }
