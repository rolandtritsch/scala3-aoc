package aoc2017.day14

import aoc2017.util.knotHash

def part2(key: Key): Int = countRegions(buildGrid(key))

private def buildGrid(key: Key): Vector[Vector[Boolean]] = (0 until 128).map { row =>
  val hashHex = knotHash(s"${key.value}-$row")
  hexToBits(hashHex)
}.toVector

private def hexToBits(hex: String): Vector[Boolean] = hex.flatMap { c =>
  val n = Integer.parseInt(c.toString, 16)
  // MSB-first: each hex digit expands to its four bits, high bit first.
  Vector((n & 0x8) != 0, (n & 0x4) != 0, (n & 0x2) != 0, (n & 0x1) != 0)
}.toVector

private def countRegions(grid: Vector[Vector[Boolean]]): Int =
  val cols = grid.head.size
  val parent = Array.tabulate(grid.size * cols)(identity)

  @scala.annotation.tailrec
  def find(i: Int): Int =
    if parent(i) == i then i
    else
      parent(i) = parent(parent(i))
      find(parent(i))

  def union(a: Int, b: Int): Unit =
    val ra = find(a)
    val rb = find(b)
    parent(ra) = rb

  // Only right and down need linking: left and up already linked to this cell
  // when their own iteration scanned the same row/column order.
  def link(r: Int, c: Int): Unit =
    val i = r * cols + c
    List((r, c + 1), (r + 1, c)).withFilter((nr, nc) => nr < grid.size && nc < cols && grid(nr)(nc))
      .foreach((nr, nc) => union(i, nr * cols + nc))

  for r <- grid.indices; c <- grid(r).indices if grid(r)(c) do link(r, c)

  val roots =
    for
      r <- grid.indices
      c <- grid(r).indices if grid(r)(c)
    yield find(r * cols + c)

  roots.distinct.size

end countRegions
