package aoc2019.day25

import scala.annotation.tailrec

// Known items that kill the droid
private val dangerousItems: Set[String] =
  Set("giant electromagnet", "molten lava", "photons", "infinite loop", "escape pod")

private def opposite(dir: String): String = dir match
  case "north" => "south"
  case "south" => "north"
  case "east"  => "west"
  case "west"  => "east"

/** Read all output from the VM until it waits for input or halts. */
@tailrec
private def drain(state: VMState, acc: Seq[Long]): (VMState, String) =
  val (newState, maybeOutput) = resume(state, Seq.empty)
  maybeOutput match
    case Some(value) => drain(newState, acc :+ value)
    case None =>
      val text = acc.map(c => c.toInt.toChar).mkString
      (newState, text)
end drain

/** Send one character to the VM and collect any output. */
@tailrec
private def feedChar(state: VMState, char: Long, acc: Seq[Long]): (VMState, Seq[Long]) =
  val (newState, maybeOutput) = resume(state, Seq(char))
  maybeOutput match
    case Some(value) => feedChar(newState, char, acc :+ value)
    case None        => (newState, acc)
end feedChar

/** Send a full command (text + newline) and read the response. */
private def command(state: VMState, cmd: String): (VMState, String) =
  val chars = cmd.map(_.toLong)
  // Feed characters one by one (VM reads them via opcode 3)
  val afterChars = chars.foldLeft(state) { (st, c) =>
    feedChar(st, c, Seq.empty)._1
  }
  // Send newline, collect output
  val (afterNL, nlOutput) = feedChar(afterChars, 10L, Seq.empty)
  val (finalSt, rest) = drain(afterNL, Seq.empty)
  val text = nlOutput.map(c => c.toInt.toChar).mkString + rest
  (finalSt, text)
end command

private def roomName(text: String): Option[String] =
  text.linesIterator.find(_.startsWith("== ")).map(_.stripPrefix("== ").stripSuffix(" =="))

private def doorList(text: String): Seq[String] =
  text.linesIterator
    .dropWhile(!_.contains("Doors here lead"))
    .drop(1)
    .takeWhile(_.startsWith("- "))
    .map(_.stripPrefix("- ").trim)
    .toSeq
end doorList

private def itemList(text: String): Seq[String] =
  text.linesIterator
    .dropWhile(!_.contains("Items here"))
    .drop(1)
    .takeWhile(_.startsWith("- "))
    .map(_.stripPrefix("- ").trim)
    .toSeq
end itemList

private def passwordIn(text: String): Option[Long] =
  """\b(\d{4,})\b""".r.findFirstMatchIn(text).map(_.group(1).toLong)

private def isAlert(text: String): Boolean =
  text.contains("Alert!") || text.contains("ejected") || text.contains("lighter") || text.contains(
    "heavier",
  )

/**
  * Part 1: Explore the ship, collect items, and find the airlock password.
  *
  * The Intcode program runs a text-adventure game where the droid explores rooms,
  * collects items, and must find the right combination of items to pass through
  * a pressure-sensitive floor at the checkpoint.
  */
def part1(input: Input): Long =
  val init = VMState.initial(input.program)
  val (st, greeting) = drain(init, Seq.empty)

  // Check if password is already in the greeting (unlikely but possible)
  passwordIn(greeting) match
    case Some(pwd) => pwd
    case None =>
      explore(st, Map.empty, Seq.empty, List.empty, null, null)
end part1

private final case class RoomInfo(dirs: Seq[String], items: Seq[String])

private def explore(
    state: VMState,
    visited: Map[String, RoomInfo],
    inventory: Seq[String],
    stack: List[(String, Seq[String])], // (roomName, remaining unexplored dirs)
    checkpointRoom: String,
    checkpointState: VMState,
): Long =
  val (st, text) = drain(state, Seq.empty)

  val rname = roomName(text).getOrElse("???")
  val doors = doorList(text)
  val items = itemList(text)

  val updatedVisited = visited + (rname -> RoomInfo(doors, items))

  // Pick up safe items
  val safeItems = items.filterNot(dangerousItems.contains)
  val (stPickup, newInv) = safeItems.foldLeft((st, inventory)) { case ((st2, inv), item) =>
    val (st3, _) = command(st2, s"take $item")
    (st3, inv :+ item)
  }

  // Check if this is the checkpoint room
  val isCheckpoint = text.contains("Checkpoint") || text.contains("pressure-sensitive")

  val finalCheckpointRoom = if isCheckpoint then rname else checkpointRoom
  val finalCheckpointState = if isCheckpoint then stPickup else checkpointState

  // Find unvisited directions
  val unseen = doors.filter { dir =>
    val (stTest, resp) = command(stPickup, dir)
    val next = roomName(resp).getOrElse("???")
    val isNew = !updatedVisited.contains(next) && !isAlert(resp) && !resp.contains("Command?")
    command(stTest, opposite(dir))
    isNew
  }

  if unseen.nonEmpty then
    val dir = unseen.head
    val (stNext, _) = command(stPickup, dir)
    explore(
      stNext,
      updatedVisited,
      newInv,
      (rname, unseen.tail) :: stack,
      finalCheckpointRoom,
      finalCheckpointState,
    )
  else if stack.nonEmpty then
    val (backRoom, remaining) = stack.head
    if remaining.nonEmpty then
      val dir = remaining.head
      val (stNext, _) = command(stPickup, dir)
      explore(
        stNext,
        updatedVisited,
        newInv,
        (backRoom, remaining.tail) :: stack.tail,
        finalCheckpointRoom,
        finalCheckpointState,
      )
    else
      // Backtrack to previous room
      if rname != backRoom then
        // Find which direction leads back
        val backDir = doors.find { d =>
          val (stTest, resp) = command(stPickup, d)
          val next = roomName(resp).getOrElse("???")
          val isBack = next == backRoom
          command(stTest, opposite(d))
          isBack
        }
        backDir match
          case Some(dir) =>
            val (stNext, _) = command(stPickup, dir)
            explore(
              stNext,
              updatedVisited,
              newInv,
              stack.tail,
              finalCheckpointRoom,
              finalCheckpointState,
            )
          case None =>
            // Can't backtrack - try to proceed with what we have
            solveAtCheckpoint(finalCheckpointState, newInv)
      else
        explore(
          stPickup,
          updatedVisited,
          newInv,
          stack.tail,
          finalCheckpointRoom,
          finalCheckpointState,
        )
  else if isCheckpoint then
    solveAtCheckpoint(stPickup, newInv)
  else if finalCheckpointRoom != null then
    // We found checkpoint earlier but need to get back to it
    solveAtCheckpoint(finalCheckpointState, newInv)
  else
    // Explored everything but no checkpoint found
    0L
end explore

/** Solve the checkpoint puzzle by trying item combinations. */
private def solveAtCheckpoint(state: VMState, inventory: Seq[String]): Long =
  // First drop all items
  val dropState = inventory.foldLeft(state) { (st, item) =>
    val (st2, _) = command(st, s"drop $item")
    st2
  }

  // Find which direction leads to the pressure plate
  val dirs = doorList(drain(dropState, Seq.empty)._2)
  val plateDir = dirs.find { d =>
    val (st2, resp) = command(dropState, d)
    val result = isAlert(resp) || resp.contains("lighter") || resp.contains("heavier") || resp.contains(
      "Analysis",
    ) || resp.contains("proceed")
    command(st2, opposite(d))
    result
  }.getOrElse(dirs.head)

  tryCombinations(dropState, inventory, plateDir)
end solveAtCheckpoint

/** Try all 2^n combinations of items. */
@tailrec
private def tryCombinations(
    baseState: VMState,
    inventory: Seq[String],
    dir: String,
    mask: Int = 0,
): Long =
  if mask >= (1 << inventory.length) then 0L
  else
    // Take items for this combination
    val itemsToTake = (0 until inventory.length).filter(i => (mask & (1 << i)) != 0).map(inventory)

    val takeState = itemsToTake.foldLeft(baseState) { (st, item) =>
      val (st2, _) = command(st, s"take $item")
      st2
    }

    // Try going through
    val (st2, resp) = command(takeState, dir)

    // Check for password
    passwordIn(resp) match
      case Some(pwd) => pwd
      case None =>
        // Drop items and try next combination
        val dropState = itemsToTake.foldLeft(st2) { (st, item) =>
          val (st3, _) = command(st, s"drop $item")
          st3
        }
        tryCombinations(dropState, inventory, dir, mask + 1)
end tryCombinations