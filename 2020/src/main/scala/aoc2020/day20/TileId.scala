package aoc2020.day20

/** A tile's unique integer ID. */
opaque type TileId = Int

private[day20] def tileId(value: Int): TileId = value

private[day20] def tileIdValue(id: TileId): Int = id
