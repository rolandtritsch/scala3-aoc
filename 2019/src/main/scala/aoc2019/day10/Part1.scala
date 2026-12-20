package aoc2019.day10

/** Find the maximum number of asteroids detectable from any single asteroid. */
def part1(map: AsteroidMap): Int = map.asteroids.map(source => countVisible(source, map.asteroids))
  .max
