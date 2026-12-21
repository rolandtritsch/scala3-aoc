package aoc2022.day16

/** One pressure-release valve, its flow rate, and the valves it connects to. */
final case class Valve(name: ValveName, flowRate: Int, tunnels: Seq[ValveName])
end Valve
