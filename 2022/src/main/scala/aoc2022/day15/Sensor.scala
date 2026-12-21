package aoc2022.day15

/** A sensor and the closest beacon it has locked on to. */
final case class Sensor(position: Position, closestBeacon: Position)
end Sensor

/** The Manhattan distance within which this sensor excludes other beacons. */
def coverageRadius(sensor: Sensor): Long = manhattanDistance(sensor.position, sensor.closestBeacon)
