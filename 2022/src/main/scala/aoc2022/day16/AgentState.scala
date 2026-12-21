package aoc2022.day16

/** One agent's position: the valves it opened, where it stands, its time left, and its pressure. */
private[day16] final case class AgentState(
    mask: Int,
    position: Int,
    minutesLeft: Int,
    pressure: Int,
)
end AgentState
