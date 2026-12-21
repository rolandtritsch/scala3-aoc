package aoc2022.day15

/** The inclusive x span a sensor covers on the given row, if any. */
def coveredSpan(sensor: Sensor, row: Long): Option[Span] =
  val reach = coverageRadius(sensor) - math.abs(sensor.position.y - row)
  Option.unless(reach < 0)(Span(sensor.position.x - reach, sensor.position.x + reach))

/** Count positions on the row that cannot contain a beacon.
  *
  * Known beacon positions are excluded even though they fall inside a sensor's exclusion span.
  */
def countCoveredOnRow(input: Input, row: Long): Long =
  val spans = mergeSpans(input.sensors.flatMap(sensor => coveredSpan(sensor, row)))
  val covered = spans.map(spanSize).sum
  val knownBeacons = beacons(input).distinct
    .count(position => position.y == row && spans.exists(span => spanContains(span, position.x)))
  covered - knownBeacons
end countCoveredOnRow
