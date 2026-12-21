package aoc2021.day19

import scala.annotation.tailrec

import aoc2021.util.AocError

/** How many beacons two scanners must share to establish their relative transform. */
private val requiredOverlap: Int = 12

/** The number of pairwise beacon distances a shared set of 12 beacons produces. */
private val requiredSharedDistances: Int = requiredOverlap * (requiredOverlap - 1) / 2

/** Count unique beacons once every scanner report is aligned to scanner 0. */
def part1(input: Input): Either[AocError, Int] = align(input.scanners).map(_.size)

private def align(scanners: Seq[ScannerReport]): Either[AocError, Set[Point3]] = scanners match
  case Seq()         => Left(AocError.ValidationError("no scanner reports to align"))
  case first +: rest =>
    val initial = scannerData(first)
    val placed = PlacedScanner(initial.report.beacons, Point3(0, 0, 0), initial.distances)
    alignRemaining(Seq(placed), rest.map(scannerData).toSeq)
end align

@tailrec
private def alignRemaining(
    placed: Seq[PlacedScanner],
    remaining: Seq[ScannerData],
): Either[AocError, Set[Point3]] =
  if remaining.isEmpty then Right(placed.flatMap(_.beacons).toSet)
  else
    findNext(placed, remaining) match
      case None =>
        Left(AocError.ValidationError(s"could not align ${remaining.length} remaining scanner(s)"))
      case Some((index, candidate, alignment)) =>
        val nextPlaced = PlacedScanner(alignment.beacons, alignment.position, candidate.distances)
        val (before, fromMatch) = remaining.splitAt(index)
        alignRemaining(placed :+ nextPlaced, before ++ fromMatch.drop(1))
end alignRemaining

private def findNext(
    placed: Seq[PlacedScanner],
    remaining: Seq[ScannerData],
): Option[(Int, ScannerData, Alignment)] =
  // Iterators are lazy so the search stops at the first scanner pair that aligns.
  remaining.zipWithIndex.iterator.flatMap { case (candidate, index) =>
    placed.iterator.flatMap { placedScanner =>
      findAlignment(placedScanner, candidate).map(alignment => (index, candidate, alignment))
    }
  }.nextOption()
end findNext

private def findAlignment(placed: PlacedScanner, candidate: ScannerData): Option[Alignment] =
  if sharedDistanceCount(placed.distances, candidate.distances) < requiredSharedDistances then None
  else
    // Lazy iterator: stop at the first orientation that yields a valid translation.
    allOrientations.iterator.flatMap { orientation =>
      val rotated = candidate.report.beacons.map(point => rotate(orientation, point))
      findTranslation(placed.beacons, rotated).map { translation =>
        Alignment(rotated.map(point => addPoints(point, translation)), translation)
      }
    }.nextOption()
end findAlignment

private def findTranslation(
    placedBeacons: Seq[Point3],
    rotatedBeacons: Seq[Point3],
): Option[Point3] =
  val translations =
    for
      placed <- placedBeacons
      rotated <- rotatedBeacons
    yield subtractPoints(placed, rotated)
  @tailrec
  def loop(remaining: Seq[Point3], counts: Map[Point3, Int]): Option[Point3] = remaining match
    case Seq()               => None
    case translation +: rest =>
      val nextCount = counts.getOrElse(translation, 0) + 1
      if nextCount >= requiredOverlap then Some(translation)
      else loop(rest, counts.updated(translation, nextCount))
  end loop
  loop(translations, Map.empty)
end findTranslation

private def scannerData(report: ScannerReport): ScannerData =
  val beacons = report.beacons
  val distances = beacons.zipWithIndex.flatMap { case (beacon, index) =>
    beacons.drop(index + 1).map(other => squaredDistance(beacon, other))
  }.foldLeft(Map.empty[Long, Int])((counts, distance) =>
    counts.updated(distance, counts.getOrElse(distance, 0) + 1)
  )
  ScannerData(report, distances)
end scannerData

private def squaredDistance(first: Point3, second: Point3): Long =
  val delta = subtractPoints(first, second)
  delta.x.toLong * delta.x + delta.y.toLong * delta.y + delta.z.toLong * delta.z

private def sharedDistanceCount(first: Map[Long, Int], second: Map[Long, Int]): Int = first
  .foldLeft(0) { case (total, (distance, count)) =>
    total + second.get(distance).fold(0)(other => math.min(count, other))
  }
