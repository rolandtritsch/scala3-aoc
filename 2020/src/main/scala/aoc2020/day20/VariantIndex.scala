package aoc2020.day20

private final case class VariantIndex(
    byTop: Map[Edge, Seq[Variant]],
    byLeft: Map[Edge, Seq[Variant]],
    byTopLeft: Map[(Edge, Edge), Seq[Variant]],
)
