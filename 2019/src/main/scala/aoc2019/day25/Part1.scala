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
    case None        =>
      val text = acc.map(c => c.toInt.toChar).mkString
      (newState, text)
end drain

/** Send one character to the VM and collect any output. */
private def feedChar(state: VMState, char: Long): (VMState, Seq[Long]) =
  val (newState, maybeOutput) = resume(state, Seq(char))
  maybeOutput match
    case Some(value) =>
      val (finalState, rest) = drain(newState, Seq.empty)
      (finalState, value +: rest.map(_.toLong))
    case None => (newState, Seq.empty)
end feedChar

/** Send a full command (text + newline) and read the response. */
private def command(state: VMState, cmd: String): (VMState, String) =
  val chars = cmd.map(_.toLong)
  val afterChars = chars.foldLeft(state)((st, c) => feedChar(st, c)._1)
  val (afterNL, nlOutput) = feedChar(afterChars, 10L)
  val text = nlOutput.map(c => c.toInt.toChar).mkString
  (afterNL, text)
end command

private def roomName(text: String): Option[String] = text.linesIterator.find(_.startsWith("== "))
  .map(_.stripPrefix("== ").stripSuffix(" =="))

private def doorList(text: String): Seq[String] = text.linesIterator
  .dropWhile(!_.contains("Doors here lead")).drop(1).takeWhile(_.startsWith("- "))
  .map(_.stripPrefix("- ").trim).toSeq

private def itemList(text: String): Seq[String] = text.linesIterator
  .dropWhile(!_.contains("Items here")).drop(1).takeWhile(_.startsWith("- "))
  .map(_.stripPrefix("- ").trim).toSeq

private def passwordIn(text: String): Option[Long] = """\b(\d{4,})\b""".r.findFirstMatchIn(text)
  .map(_.group(1).toLong)

private def isAlert(text: String): Boolean = text.contains("Alert!") || text.contains("ejected") ||
  text.contains("lighter") || text.contains("heavier")

/** Part 1: Explore the ship, collect items, and find the airlock password. */
def part1(input: Input): Long =
  val init = VMState.initial(input.program)
  val (st, greeting) = drain(init, Seq.empty)
  passwordIn(greeting)
    .getOrElse(explore(st, greeting, Map.empty, Seq.empty, List.empty, None, None))

private final case class RoomInfo(dirs: Seq[String], items: Seq[String])

@tailrec
private def explore(
    state: VMState,
    text: String,
    visited: Map[String, RoomInfo],
    inventory: Seq[String],
    stack: List[(String, Seq[String])],
    checkpointRoom: Option[String],
    checkpointState: Option[VMState],
): Long =
  val rname = roomName(text).getOrElse("???")
  val doors = doorList(text)
  val items = itemList(text)
  val updatedVisited = visited + (rname -> RoomInfo(doors, items))

  // Pick up safe items
  val safeItems = items.filterNot(dangerousItems.contains)
  val (stPickup, newInv) = safeItems.foldLeft((state, inventory)) { case ((st2, inv), item) =>
    val (st3, _) = command(st2, s"take $item")
    (st3, inv :+ item)
  }

  // Check if this is the checkpoint room
  val isCheckpoint = text.contains("Checkpoint") || text.contains("pressure-sensitive")
  val finalCheckpointRoom = if isCheckpoint then Some(rname) else checkpointRoom
  val finalCheckpointState = if isCheckpoint then Some(stPickup) else checkpointState

  // Find unvisited directions by peeking
  val unseen = doors.filter { dir =>
    val (stTest, resp) = command(stPickup, dir)
    val next = roomName(resp).getOrElse("???")
    val isNew = !updatedVisited.contains(next) && !isAlert(resp)
    command(stTest, opposite(dir))
    isNew
  }

  if unseen.nonEmpty then
    val dir = unseen.head
    val (stNext, resp) = command(stPickup, dir)
    explore(
      stNext,
      resp,
      updatedVisited,
      newInv,
      (rname, unseen.tail) :: stack,
      finalCheckpointRoom,
      finalCheckpointState,
    )
  else if stack.nonEmpty then
    val (backRoom, remaining) = stack.head
    // Backtrack to parent room if needed
    if rname != backRoom then
      val backDir = doors.find { d =>
        val (stTest, resp) = command(stPickup, d)
        val next = roomName(resp).getOrElse("???")
        val isBack = next == backRoom
        command(stTest, opposite(d))
        isBack
      }
      backDir match
        case Some(dir) =>
          val (stBack, respBack) = command(stPickup, dir)
          if remaining.nonEmpty then
            val nextDir = remaining.head
            val (stNext, respNext) = command(stBack, nextDir)
            explore(
              stNext,
              respNext,
              updatedVisited,
              newInv,
              (backRoom, remaining.tail) :: stack.tail,
              finalCheckpointRoom,
              finalCheckpointState,
            )
          else
            explore(
              stBack,
              respBack,
              updatedVisited,
              newInv,
              stack.tail,
              finalCheckpointRoom,
              finalCheckpointState,
            )
        case None =>
          val cpSt = finalCheckpointState.getOrElse(stPickup)
          solveAtCheckpoint(cpSt, newInv)
    else if remaining.nonEmpty then
      val nextDir = remaining.head
      val (stNext, respNext) = command(stPickup, nextDir)
      explore(
        stNext,
        respNext,
        updatedVisited,
        newInv,
        (backRoom, remaining.tail) :: stack.tail,
        finalCheckpointRoom,
        finalCheckpointState,
      )
    else
      explore(
        stPickup,
        text,
        updatedVisited,
        newInv,
        stack.tail,
        finalCheckpointRoom,
        finalCheckpointState,
      )
  else if isCheckpoint then solveAtCheckpoint(stPickup, newInv)
  else
    finalCheckpointState match
      case Some(cpSt) => solveAtCheckpoint(cpSt, newInv)
      case None       => 0L
end explore

/** Solve the checkpoint puzzle by trying item combinations. */
private def solveAtCheckpoint(state: VMState, inventory: Seq[String]): Long =
  // First drop all items
  val dropState = inventory.foldLeft(state) { (st, item) =>
    val (st2, _) = command(st, s"drop $item")
    st2
  }

  // Try each direction to find the pressure plate
  val plateDir = Seq("north", "south", "east", "west").find { d =>
    val (st2, resp) = command(dropState, d)
    val result = isAlert(resp) || resp.contains("lighter") || resp.contains("heavier") ||
      resp.contains("Analysis") || resp.contains("proceed")
    command(st2, opposite(d))
    result
  }.getOrElse("north")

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
    val itemsToTake = (0 until inventory.length).withFilter(i => (mask & (1 << i)) != 0)
      .map(inventory)
    val takeState = itemsToTake.foldLeft(baseState) { (st, item) =>
      val (st2, _) = command(st, s"take $item")
      st2
    }
    val (st2, resp) = command(takeState, dir)
    val password = passwordIn(resp)
    if password.isEmpty then
      val dropState = itemsToTake.foldLeft(st2) { (st, item) =>
        val (st3, _) = command(st, s"drop $item")
        st3
      }
      tryCombinations(dropState, inventory, dir, mask + 1)
    else password.getOrElse(0L)
end tryCombinations
