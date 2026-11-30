package aoc2017.day13

def part1(input: Input): Int = input.layers.values.foldLeft(0) { (severity, layer) =>
  if isCaught(layer) then severity + layer.depth * layer.range else severity
}

def isCaught(layer: Layer): Boolean =
  val period = 2 * (layer.range - 1)
  if period == 0 then true else layer.depth % period == 0
