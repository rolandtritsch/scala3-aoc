package aoc2019.day08

/** Find the layer with the fewest '0' digits, then multiply its count of '1' digits by its count of
  * '2' digits.
  */
def part1(image: Image): Int =
  val targetLayer = image.layers.minBy(layer => layer.count(_ == '0'))
  targetLayer.count(_ == '1') * targetLayer.count(_ == '2')
end part1
