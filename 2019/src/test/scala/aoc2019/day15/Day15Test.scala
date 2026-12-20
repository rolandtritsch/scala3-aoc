package aoc2019.day15

import zio.*
import zio.test.*

object Day15Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day15")(
    test("parse example program") {
      val program = "1,0,0,0,99"
      val result = parse("test", program)
      assertTrue(result.isRight) && assertTrue(result.map(_.program(0)).getOrElse(-1L) == 1L) &&
      assertTrue(result.map(_.program(4)).getOrElse(-1L) == 99L)
    },
    test("resume halts on opcode 99") {
      val program = Memory(99L)
      val state = VMState.initial(program)
      val (newState, output) = resume(state, Seq.empty)
      assertTrue(newState.halted) && assertTrue(output.isEmpty)
    },
    test("add instruction works") {
      val program = Memory(1L, 0L, 0L, 0L, 99L) // 1+1=2 at position 0
      val state = VMState.initial(program)
      val (finalState, _) = resume(state, Seq.empty)
      // resume only runs one step - need runToCompletion
      val (s, _) = runToCompletion(state, Seq.empty)
      assertTrue(s.memory(0) == 2L)
    },
    test("output instruction works") {
      val program = Memory(104L, 42L, 99L) // output 42
      val state = VMState.initial(program)
      val (newState, output) = resume(state, Seq.empty)
      assertTrue(output.contains(42L))
    },
    test("direction commands and status codes") {
      // Test that Direction enum has correct values
      assertTrue(Direction.North.command == 1L) && assertTrue(Direction.South.command == 2L) &&
      assertTrue(Direction.West.command == 3L) && assertTrue(Direction.East.command == 4L)
    },
    test("reverse direction is correct") {
      assertTrue(reverse(Direction.North) == Direction.South) &&
      assertTrue(reverse(Direction.South) == Direction.North) &&
      assertTrue(reverse(Direction.West) == Direction.East) &&
      assertTrue(reverse(Direction.East) == Direction.West)
    },
    test("Pos moves correctly") {
      val p = Pos(0, 0)
      assertTrue(p.north == Pos(0, -1)) && assertTrue(p.south == Pos(0, 1)) &&
      assertTrue(p.west == Pos(-1, 0)) && assertTrue(p.east == Pos(1, 0))
    },
    test("fill minutes on the example map") {
      val rows = Seq(" ##", "#..##", "#.#..#", "#.O.#", " ###")
      val tiles = rows.zipWithIndex.flatMap { case (row, y) =>
        row.zipWithIndex.collect {
          case ('#', x) => Pos(x, y) -> Tile.Wall
          case ('.', x) => Pos(x, y) -> Tile.Open
          case ('O', x) => Pos(x, y) -> Tile.Oxygen
        }
      }.toMap
      assertTrue(fillMinutes(AreaMap(tiles), Pos(2, 3)).contains(4))
    },
    test("real input: part1 is 210") {
      for
        input <- readFile("inputs/Day15.txt")
        result = part1(input)
      yield assertTrue(result == 210L)
    },
    test("real input: part2 is 290") {
      for
        input <- readFile("inputs/Day15.txt")
        result = part2(input)
      yield assertTrue(result == 290L)
    },
  )
  end spec

end Day15Test
