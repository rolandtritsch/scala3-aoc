package aoc2025.day10

import aoc2025.util.AocError

/** Sum the fewest button presses needed to configure each machine's indicator lights. */
def part1(factory: Factory): Either[AocError, Int] = factory.machines
  .foldLeft[Either[AocError, Int]](Right(0)) { (acc, machine) =>
    for
      total <- acc
      presses <- minPresses(machine)
    yield total + presses
  }
end part1

/** Fewest presses needed to reach one machine's target lights.
  *
  * Pressing a button twice cancels out, so an optimal sequence uses each button at most once and
  * every light configuration appears as one bit mask. Breadth-first search from the all-off
  * configuration explores masks in increasing press count, so the first reach of the target is
  * minimal.
  */
private def minPresses(machine: Machine): Either[AocError, Int] =
  val buttons = machine.buttons.map(buttonMask)
  val target = diagramMask(machine.diagram)
  search(target, buttons, Vector(0), Set(0), 0)
    .toRight(AocError.ValidationError(s"no button sequence reaches indicator diagram $target"))

/** Breadth-first search over light masks, one frontier layer per additional button press. */
@scala.annotation.tailrec
private def search(
    target: Int,
    buttons: Seq[Int],
    frontier: Vector[Int],
    visited: Set[Int],
    presses: Int,
): Option[Int] =
  if frontier.isEmpty then None
  else if frontier.contains(target) then Some(presses)
  else
    val next = frontier.flatMap(state => buttons.map(button => state ^ button))
      .filterNot(visited.contains).distinct
    search(target, buttons, next, visited ++ next, presses + 1)
end search

/** Bit mask of the lights that must be on, with light `i` in bit `i`. */
private def diagramMask(diagram: LightDiagram): Int = diagram.lights.zipWithIndex
  .foldLeft(0) { case (mask, (on, index)) => if on then mask | (1 << index) else mask }

/** Bit mask of the lights a button toggles, with light `i` in bit `i`. */
private def buttonMask(button: Button): Int = button.lights
  .foldLeft(0)((mask, index) => mask | (1 << index))
