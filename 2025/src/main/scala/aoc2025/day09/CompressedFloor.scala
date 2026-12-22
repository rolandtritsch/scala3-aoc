package aoc2025.day09

/** Compressed coordinates and their prefix sum of blocked grid representatives. */
private final case class CompressedFloor(
    columns: Vector[Int],
    rows: Vector[Int],
    blockedPrefix: Array[Array[Int]],
)
