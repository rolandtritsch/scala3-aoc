package aoc2021.day19

/** A scanner report with its rotation- and translation-invariant distance multiset. */
private final case class ScannerData(report: ScannerReport, distances: Map[Long, Int])
end ScannerData
