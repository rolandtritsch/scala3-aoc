package aoc2018.day22

private val GeologicXFactor = 16807
private val GeologicYFactor = 48271
private val ErosionModulus = 20183

/** @return
  *   the total risk level of the rectangle whose top-left is `0,0` and bottom-right is the target.
  */
def part1(scan: Scan): Int =
  val erosion = erosionLevels(scan)
  (for
    y <- 0 to scan.target.y
    x <- 0 to scan.target.x
  yield regionFrom(erosion(x)(y)).risk).sum
end part1

/** Erosion level of every region in the rectangle from `0,0` to the target.
  *
  * Each region's geologic index follows the first matching rule: the mouth and target are both 0;
  * the top row is its `x` times 16807; the left column is its `y` times 48271; everything else is
  * the product of the erosion levels to its left and above, which the row-major traversal computes
  * first.
  */
private def erosionLevels(scan: Scan): Array[Array[Int]] =
  val width = scan.target.x + 1
  val height = scan.target.y + 1
  val erosion = Array.ofDim[Int](width, height)
  for
    y <- 0 until height
    x <- 0 until width
  do
    val geologicIndex =
      if (x == 0 && y == 0) || (x == scan.target.x && y == scan.target.y) then 0
      else if y == 0 then x * GeologicXFactor
      else if x == 0 then y * GeologicYFactor
      else erosion(x - 1)(y) * erosion(x)(y - 1)
    erosion(x)(y) = (geologicIndex + scan.depth) % ErosionModulus
  erosion
end erosionLevels
