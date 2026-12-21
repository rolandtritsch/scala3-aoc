package aoc2021.day02

/** A single planned submarine command and its distance. */
enum Command:
  case Forward(distance: Int)
  case Down(distance: Int)
  case Up(distance: Int)
end Command

/** Parse one command line such as `forward 6`, requiring a known word and non-negative distance. */
private[day02] def parseCommand(text: String): Option[Command] =
  val tokens = text.trim.split("\\s+").toSeq
  tokens match
    case Seq(keyword, distanceText) => distanceText.toIntOption.flatMap { distance =>
        if distance < 0 then None
        else
          PartialFunction.condOpt(keyword):
            case "forward" => Command.Forward(distance)
            case "down"    => Command.Down(distance)
            case "up"      => Command.Up(distance)
      }
    case _ => None
end parseCommand
