package aoc2023.day15

import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val example: String = "rn=1,cm-,qp=3,cm=2,qp-,pc=4,ot=9,ab=5,pc-,pc=6,ot=7"

  private def parsed(input: String): Option[Seq[Step]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day15")(
    test("hash matches the official HASH example"):
      assertTrue(hash("HASH") == 52)
    ,
    test("hash matches the official step hashes"):
      assertTrue(
        Seq("rn=1" -> 30, "cm-" -> 253, "qp=3" -> 97)
          .forall((text, expected) => hash(text) == expected)
      )
    ,
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(steps =>
        steps.length == 11 && steps.map(stepText).take(3) == Seq("rn=1", "cm-", "qp=3") &&
          steps.lift(1).map(_.operation) == Some(Operation.Remove) &&
          steps.lastOption.map(stepText) == Some("ot=7")
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse ignores newline characters inside the sequence"):
      assertTrue(parse("test", "rn=1,cm-\n,qp=3").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a trailing comma")(assertTrue(parse("test", "rn=1,").isLeft)),
    test("parse rejects a step with no operation")(assertTrue(parse("test", "rn").isLeft)),
    test("parse rejects an uppercase label")(assertTrue(parse("test", "RN=1").isLeft)),
    test("parse rejects a focal length of zero")(assertTrue(parse("test", "rn=0").isLeft)),
    test("parse rejects a multi-digit focal length")(assertTrue(parse("test", "rn=10").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(1320))
    ,
    test("part1 of an empty sequence is zero")(assertTrue(part1(Seq.empty) == 0)),
    test("real input: part1"):
      for
        steps <- readFile("inputs/Day15.txt")
        result = part1(steps)
      yield assertTrue(result == 504449)
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(145))
    ,
    test("part2 of an empty sequence is zero")(assertTrue(part2(Seq.empty) == 0)),
    test("part2 replaces a lens in its existing slot"):
      assertTrue(parsed("rn=1,cm=2,rn=9").map(part2) == Some(13))
    ,
    test("part2 closes the slot gap after removing a lens"):
      assertTrue(parsed("rn=1,cm=2,rn-").map(part2) == Some(2))
    ,
    test("real input: part2"):
      for
        steps <- readFile("inputs/Day15.txt")
        result = part2(steps)
      yield assertTrue(result == 262044),
  )
  end spec

end Day15Test
