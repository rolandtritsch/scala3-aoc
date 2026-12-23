package aoc2025.day10

import aoc2025.util.AocError

/** Sum the fewest button presses needed to reach each machine's joltage requirements. */
def part2(factory: Factory): Either[AocError, Int] = factory.machines
  .foldLeft[Either[AocError, Int]](Right(0)) { (acc, machine) =>
    for
      total <- acc
      presses <- minJoltagePresses(machine)
    yield total + presses
  }
end part2

/** Minimal number of presses, or a validation error when a machine has no usable buttons. */
private def minJoltagePresses(machine: Machine): Either[AocError, Int] =
  val target = machine.joltages.toVector
  val rows = machineRows(machine, target.length)
  if target.isEmpty || rows.isEmpty then
    Left(AocError.ValidationError("machine has no joltage requirements or buttons"))
  else
    val columnCount = rows.head.length
    val columnVectors = Vector
      .tabulate(columnCount)(column => Vector.tabulate(rows.length)(row => rows(row)(column)))
    val basisColumns = independentIndices(columnVectors)
    val rowVectors = Vector.tabulate(rows.length)(row => basisColumns.map(rows(row)))
    val basisRows = independentIndices(rowVectors)
    val rank = basisColumns.length
    if rank == 0 || basisRows.length != rank then
      Left(AocError.ValidationError("machine button matrix has no independent columns"))
    else
      val basisMatrix = Vector.tabulate(rank) { rowIndex =>
        Vector.tabulate(rank) { columnIndex =>
          Fraction(rows(basisRows(rowIndex))(basisColumns(columnIndex)).toLong, 1L)
        }
      }
      invertMatrix(basisMatrix)
        .flatMap(inverse => minPressesFromInverse(target, rows, basisColumns, basisRows, inverse))
end minJoltagePresses

/** Build the button-by-counter matrix: one row per joltage counter, one column per button. */
private def machineRows(machine: Machine, rowCount: Int): Vector[Vector[Int]] =
  val buttons = machine.buttons.toVector
  Vector.tabulate(rowCount) { row =>
    Vector.tabulate(buttons.length)(column => if buttons(column).lights.contains(row) then 1 else 0)
  }

/** Indices of the vectors that form a basis of their span, keeping input order. */
private def independentIndices(vectors: Vector[Vector[Int]]): Vector[Int] =
  val reduced = vectors.zipWithIndex
    .foldLeft((Vector.empty[Int], Vector.empty[(Int, Vector[Fraction])])) {
      case ((selected, pivots), (vector, index)) =>
        val reducedVector = reduceVector(vector.map(value => Fraction(value.toLong, 1L)), pivots)
        firstNonZero(reducedVector) match
          case None                    => (selected, pivots)
          case Some((pivotRow, pivot)) =>
            val normalized = reducedVector.map(value => value / pivot)
            val updatedPivots = pivots.map { case (row, basis) =>
              val factor = basis(pivotRow)
              (row, if factor.isZero then basis else subtractMultiple(basis, normalized, factor))
            }
            (selected :+ index, (updatedPivots :+ (pivotRow, normalized)).sortBy(_._1))
    }
  reduced._1
end independentIndices

/** Reduce one vector against the already-normalized pivot basis. */
private def reduceVector(
    vector: Vector[Fraction],
    pivots: Vector[(Int, Vector[Fraction])],
): Vector[Fraction] = pivots.foldLeft(vector) { case (current, (pivotRow, pivot)) =>
  val factor = current(pivotRow)
  if factor.isZero then current else subtractMultiple(current, pivot, factor)
}
end reduceVector

/** First nonzero coordinate of a rational vector. */
private def firstNonZero(vector: Vector[Fraction]): Option[(Int, Fraction)] = vector.zipWithIndex
  .find { case (value, _) => !value.isZero }.map { case (value, index) => (index, value) }

/** Subtract a multiple of one vector from another component-wise. */
private def subtractMultiple(
    vector: Vector[Fraction],
    pivot: Vector[Fraction],
    factor: Fraction,
): Vector[Fraction] = vector.lazyZip(pivot).map((value, pivotValue) => value - factor * pivotValue)

/** Invert a square rational matrix via Gauss-Jordan elimination. */
private def invertMatrix(
    matrix: Vector[Vector[Fraction]]
): Either[AocError, Vector[Vector[Fraction]]] =
  val size = matrix.length
  val augmented = matrix.zipWithIndex.map { case (row, index) =>
    row ++
      Vector
        .tabulate(size)(column => if column == index then Fraction(1L, 1L) else Fraction(0L, 1L))
  }
  (0 until size).foldLeft[Either[AocError, Vector[Vector[Fraction]]]](Right(augmented)) {
    case (acc, column) => acc.flatMap(rows => pivotAndEliminate(rows, column))
  }.map(_.map(_.drop(size)))
end invertMatrix

/** Pivot on one augmented-matrix column and clear it from every other row. */
private def pivotAndEliminate(
    rows: Vector[Vector[Fraction]],
    column: Int,
): Either[AocError, Vector[Vector[Fraction]]] = (column until rows.length)
  .find(row => !rows(row)(column).isZero) match
  case None        => Left(AocError.ValidationError("button matrix is singular"))
  case Some(pivot) =>
    val scaled = rows.updated(pivot, rows(pivot).map(value => value / rows(pivot)(column)))
    val swapped = swapRows(scaled, pivot, column)
    val eliminated = swapped.zipWithIndex.map { case (row, index) =>
      if index == column then row
      else
        val factor = row(column)
        if factor.isZero then row else subtractMultiple(row, swapped(column), factor)
    }
    Right(eliminated)
end pivotAndEliminate

/** Swap two matrix rows. */
private def swapRows(
    rows: Vector[Vector[Fraction]],
    first: Int,
    second: Int,
): Vector[Vector[Fraction]] =
  if first == second then rows else rows.updated(first, rows(second)).updated(second, rows(first))
end swapRows

/** Compute the scaled affine model of the free variables once an invertible basis is known. */
private def minPressesFromInverse(
    target: Vector[Int],
    rows: Vector[Vector[Int]],
    basisColumns: Vector[Int],
    basisRows: Vector[Int],
    inverse: Vector[Vector[Fraction]],
): Either[AocError, Int] =
  val rank = basisColumns.length
  val denominator = inverse.flatten.map(_.den).foldLeft(1L)(lcm)
  val scaledInverse = inverse.map(_.map(entry => entry.num * (denominator / entry.den)))
  val pNumerator = Vector.tabulate(rank) { variable =>
    (0 until rank)
      .map(equation => scaledInverse(variable)(equation) * target(basisRows(equation)).toLong).sum
  }
  val consistent = rows.indices.forall { row =>
    val lhs = basisColumns.zipWithIndex.map { case (column, variable) =>
      rows(row)(column).toLong * pNumerator(variable)
    }.sum
    lhs == target(row).toLong * denominator
  }
  if !consistent then
    Left(AocError.ValidationError("machine joltage requirements cannot be reached by its buttons"))
  else
    val freeColumns = rows.head.indices.filterNot(basisColumns.contains).toVector
    val qNumerator = Vector.tabulate(rank) { variable =>
      freeColumns.map { column =>
        -(0 until rank).map(equation =>
          scaledInverse(variable)(equation) * rows(basisRows(equation))(column).toLong
        ).sum
      }
    }
    val freeBounds = freeColumns.map { column =>
      rows.indices.withFilter(row => rows(row)(column) != 0).map(target).minOption.getOrElse(0)
    }
    val model = JoltageModel(freeBounds, pNumerator, qNumerator, denominator)
    searchFreeVariables(model, 0, Vector.empty, None)
      .toRight(AocError.ValidationError("machine joltage requirements cannot be reached"))
      .map(_.toInt)
end minPressesFromInverse

/** Enumerate all bounded free-variable assignments and keep the cheapest valid basis solution. */
private def searchFreeVariables(
    model: JoltageModel,
    freeIndex: Int,
    freeValues: Vector[Int],
    best: Option[Long],
): Option[Long] =
  if freeIndex == model.freeBounds.length then evaluateCandidate(model, freeValues, best)
  else
    (0 to model.freeBounds(freeIndex)).foldLeft(best) { (currentBest, value) =>
      searchFreeVariables(model, freeIndex + 1, freeValues :+ value, currentBest)
    }
end searchFreeVariables

/** Validate one free-variable assignment, updating the best total press count when feasible. */
private def evaluateCandidate(
    model: JoltageModel,
    freeValues: Vector[Int],
    best: Option[Long],
): Option[Long] =
  val basisValues = model.pNumerator.indices.map { variable =>
    val numerator = model.pNumerator(variable) + model.qNumerator(variable).lazyZip(freeValues)
      .map((coefficient, value) => coefficient * value.toLong).sum
    Option
      .unless(numerator % model.denominator != 0 || numerator < 0)(numerator / model.denominator)
  }
  if basisValues.forall(_.isDefined) then
    val total = basisValues.flatten.sum + freeValues.map(_.toLong).sum
    Some(best.fold(total)(_.min(total)))
  else best
end evaluateCandidate

/** Build a normalized fraction with a positive denominator. */
private def fraction(num: Long, den: Long): Fraction =
  val sign = if den < 0 then -1 else 1
  val divisor = gcd(math.abs(num), math.abs(den))
  Fraction(num / divisor * sign, den / divisor * sign)

/** Greatest common divisor of two values. */
@scala.annotation.tailrec
private def gcd(a: Long, b: Long): Long = if b == 0 then a else gcd(b, a % b)

/** Least common multiple of two values, treating zero as the identity. */
private def lcm(a: Long, b: Long): Long =
  if a == 0 then b else if b == 0 then a else math.abs(a / gcd(a, b) * b)
