package aoc2022.day06

/** Report the processed-character count at the end of the first window of `markerLength` characters
  * that are all distinct, or None when no such window fits in the stream.
  */
def firstMarkerEnd(stream: Datastream, markerLength: Int): Option[Int] = datastreamValue(stream)
  .sliding(markerLength).zipWithIndex.collectFirst {
    case (candidate, index) if candidate.distinct.length == markerLength => index + markerLength
  }
