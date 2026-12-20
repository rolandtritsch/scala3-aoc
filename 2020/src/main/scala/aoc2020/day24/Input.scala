package aoc2020.day24

/** One direction path per entry; each path starts from the reference tile and names a tile to flip.
  */
final case class Input(paths: Seq[Seq[Direction]])
