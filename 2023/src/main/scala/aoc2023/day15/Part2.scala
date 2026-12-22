package aoc2023.day15

private val boxCount: Int = 256

/** Run every HASHMAP step across the 256 boxes and sum the focusing power of the lenses. */
def part2(steps: Seq[Step]): Int =
  val boxes = steps.foldLeft(Vector.fill(boxCount)(Vector.empty[Lens]))(applyStep)
  boxes.zipWithIndex.map { (lenses, boxIndex) =>
    lenses.zipWithIndex
      .map((lens, slotIndex) => focusingPower(boxIndex, slotIndex, lens.focalLength)).sum
  }.sum
end part2

private def applyStep(boxes: Vector[Vector[Lens]], step: Step): Vector[Vector[Lens]] =
  val boxIndex = hash(labelText(step.label)) % boxCount
  // `boxes` always has `boxCount` entries, so the modulo index is in range.
  boxes.updated(boxIndex, applyToBox(boxes(boxIndex), step))

private def applyToBox(box: Vector[Lens], step: Step): Vector[Lens] = step.operation match
  case Operation.Remove     => box.filterNot(lens => sameLabel(lens.label, step.label))
  case Operation.Set(focal) =>
    val slot = box.indexWhere(lens => sameLabel(lens.label, step.label))
    if slot < 0 then box :+ Lens(step.label, focal) else box.updated(slot, Lens(step.label, focal))

private def sameLabel(first: Label, second: Label): Boolean = labelText(first) == labelText(second)

private def focusingPower(boxIndex: Int, slotIndex: Int, focalLength: FocalLength): Int =
  (boxIndex + 1) * (slotIndex + 1) * focalLengthValue(focalLength)
