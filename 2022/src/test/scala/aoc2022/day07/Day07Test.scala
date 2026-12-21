package aoc2022.day07

import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example = """$ cd /
                          |$ ls
                          |dir a
                          |14848514 b.txt
                          |8504156 c.dat
                          |dir d
                          |$ cd a
                          |$ ls
                          |dir e
                          |29116 f
                          |2557 g
                          |62596 h.lst
                          |$ cd e
                          |$ ls
                          |584 i
                          |$ cd ..
                          |$ cd ..
                          |$ cd d
                          |$ ls
                          |4060174 j
                          |8033020 d.log
                          |5626152 d.ext
                          |7214296 k""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  private def sizeOf(input: Input, text: String): Option[Long] = directorySizes(input)
    .collectFirst { case (path, size) if pathText(path) == text => size }

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse reads the official example directories"):
      assertTrue(parsed(example).exists(input =>
        input.directories.keys.map(pathText).toSet == Set("/", "/a", "/a/e", "/d")
      ))
    ,
    test("directorySizes totals the official example"):
      assertTrue(
        parsed(example).flatMap(input => sizeOf(input, "/")) == Some(48381165L),
        parsed(example).flatMap(input => sizeOf(input, "/a")) == Some(94853L),
        parsed(example).flatMap(input => sizeOf(input, "/a/e")) == Some(584L),
        parsed(example).flatMap(input => sizeOf(input, "/d")) == Some(24933642L),
      )
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s"  $example\n").isRight)
    ,
    test("parse treats a directory that was never listed as empty"):
      assertTrue(parsed("$ cd /\n$ ls\ndir a").flatMap(input => sizeOf(input, "/a")) == Some(0L))
    ,
    test("parse accepts a session that revisits a directory without listing it again"):
      assertTrue(parse("test", "$ cd /\n$ ls\ndir a\n$ cd a\n$ cd ..\n$ cd a").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a session that does not start with cd /"):
      assertTrue(parse("test", "$ ls\n123 a").isLeft)
    ,
    test("parse rejects output outside an ls"):
      assertTrue(parse("test", "$ cd /\n123 a").isLeft)
    ,
    test("parse rejects an unknown command"):
      assertTrue(parse("test", "$ cd /\n$ pwd").isLeft)
    ,
    test("parse rejects cd with no target")(assertTrue(parse("test", "$ cd /\n$ cd").isLeft)),
    test("parse rejects cd .. at the root")(assertTrue(parse("test", "$ cd /\n$ cd ..").isLeft)),
    test("parse rejects cd into a directory that was not listed"):
      assertTrue(parse("test", "$ cd /\n$ ls\ndir a\n$ cd b").isLeft)
    ,
    test("parse rejects cd into a file"):
      assertTrue(parse("test", "$ cd /\n$ ls\n123 a\n$ cd a").isLeft)
    ,
    test("parse rejects a repeated ls")(assertTrue(parse("test", "$ cd /\n$ ls\n$ ls").isLeft)),
    test("parse rejects a malformed listing line"):
      assertTrue(parse("test", "$ cd /\n$ ls\n123").isLeft)
    ,
    test("parse rejects a file whose size is not a number"):
      assertTrue(parse("test", "$ cd /\n$ ls\nabc a").isLeft)
    ,
    test("parse rejects a listing with a duplicate name"):
      assertTrue(parse("test", "$ cd /\n$ ls\ndir a\ndir a").isLeft)
    ,
    test("parse rejects a directory name the session cannot navigate"):
      assertTrue(parse("test", "$ cd /\n$ ls\ndir ..").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(95437L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2) == Some(24933642L))
    ,
    test("part2 picks the smallest directory when the disk is already empty enough"):
      assertTrue(parsed("$ cd /\n$ ls\n5 a").flatMap(part2) == Some(5L))
    ,
    test("part2 returns None when no directory was listed"):
      assertTrue(parsed("$ cd /").flatMap(part2) == None)
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day07.txt") yield assertTrue(part1(input) == 1581595L)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day07.txt") yield assertTrue(part2(input) == Some(1544176L)),
  )
  end spec

end Day07Test
