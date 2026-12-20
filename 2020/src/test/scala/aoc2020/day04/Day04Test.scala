package aoc2020.day04

import aoc2020.util.AocError
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "ecl:gry pid:860033327 eyr:2020 hcl:#fffffd",
    "byr:1937 iyr:2017 cid:147 hgt:183cm",
    "",
    "iyr:2013 ecl:amb cid:350 eyr:2023 pid:028048884",
    "hcl:#cfa07d byr:1929",
    "",
    "hcl:#ae17e1 iyr:2013",
    "eyr:2024",
    "ecl:brn pid:760753108 byr:1931",
    "hgt:179cm",
    "",
    "hcl:#cfa07d eyr:2025 pid:166559648",
    "iyr:2011 ecl:brn hgt:59in",
  ).mkString("\n")

  private val invalidPassports: String = Seq(
    "eyr:1972 cid:100",
    "hcl:#18171d ecl:amb hgt:170 pid:186cm iyr:2018 byr:1926",
    "",
    "iyr:2019",
    "hcl:#602927 eyr:1967 hgt:170cm",
    "ecl:grn pid:012533040 byr:1946",
    "",
    "hcl:dab227 iyr:2012",
    "ecl:brn hgt:182cm pid:021572410 eyr:2020 byr:1992 cid:277",
    "",
    "hgt:59cm ecl:zzz",
    "eyr:2038 hcl:74454a iyr:2023",
    "pid:3556412378 byr:2007",
  ).mkString("\n")

  private val validPassports: String = Seq(
    "pid:087499704 hgt:74in ecl:grn iyr:2012 eyr:2030 byr:1980",
    "hcl:#623a2f",
    "",
    "eyr:2029 ecl:blu cid:129 byr:1989",
    "iyr:2014 pid:896056539 hcl:#a97842 hgt:165cm",
    "",
    "hcl:#888785",
    "hgt:164cm byr:2001 iyr:2015 cid:88",
    "pid:545766238 ecl:hzl",
    "eyr:2022",
    "",
    "iyr:2010 hgt:158cm hcl:#b6652a ecl:blu byr:1944 eyr:2021 pid:093154719",
  ).mkString("\n")

  private def passportText(
      byr: String = "1937",
      iyr: String = "2017",
      eyr: String = "2020",
      hgt: String = "183cm",
      hcl: String = "#123abc",
      ecl: String = "blu",
      pid: String = "000000001",
  ): String = s"byr:$byr iyr:$iyr eyr:$eyr hgt:$hgt hcl:$hcl ecl:$ecl pid:$pid"
  end passportText

  private def acceptsPart2(text: String): Boolean = parse("test", text).toOption
    .exists(input => part2(input) == 1)

  def spec: Spec[Any, AocError] = suite("Day04")(
    test("parse reads passports from the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(_.passports.length == 4))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n\n").isLeft)),
    test("parse rejects a token without a colon") {
      assertTrue(parse("test", "byr:1937 broken").isLeft)
    },
    test("parse rejects an unknown field")(assertTrue(parse("test", "byr:1937 xxx:2020").isLeft)),
    test("parse rejects an empty value")(assertTrue(parse("test", "byr:1937 hcl:").isLeft)),
    test("parse rejects a duplicate field")(assertTrue(parse("test", "byr:1937 byr:1938").isLeft)),
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 2))
    },
    test("part1 ignores a missing cid") {
      val parsed = parse("test", passportText())
      assertTrue(parsed.toOption.exists(input => part1(input) == 1))
    },
    test("part1 rejects a passport missing a required field") {
      val parsed = parse("test", "byr:1937 iyr:2017 eyr:2020 hgt:183cm hcl:#123abc ecl:blu")
      assertTrue(parsed.toOption.exists(input => part1(input) == 0))
    },
    test("part2 rejects all official invalid passports") {
      val parsed = parse("test", invalidPassports)
      assertTrue(parsed.toOption.exists(input => part2(input) == 0))
    },
    test("part2 accepts all official valid passports") {
      val parsed = parse("test", validPassports)
      assertTrue(parsed.toOption.exists(input => part2(input) == 4))
    },
    test("part2 validates byr range") {
      assertTrue(
        !acceptsPart2(passportText(byr = "1919")),
        acceptsPart2(passportText(byr = "1920")),
        acceptsPart2(passportText(byr = "2002")),
        !acceptsPart2(passportText(byr = "2003")),
      )
    },
    test("part2 validates iyr range") {
      assertTrue(
        !acceptsPart2(passportText(iyr = "2009")),
        acceptsPart2(passportText(iyr = "2010")),
        acceptsPart2(passportText(iyr = "2020")),
        !acceptsPart2(passportText(iyr = "2021")),
      )
    },
    test("part2 validates eyr range") {
      assertTrue(
        !acceptsPart2(passportText(eyr = "2019")),
        acceptsPart2(passportText(eyr = "2020")),
        acceptsPart2(passportText(eyr = "2030")),
        !acceptsPart2(passportText(eyr = "2031")),
      )
    },
    test("part2 validates hgt") {
      assertTrue(
        acceptsPart2(passportText(hgt = "60in")),
        acceptsPart2(passportText(hgt = "59in")),
        acceptsPart2(passportText(hgt = "76in")),
        acceptsPart2(passportText(hgt = "150cm")),
        acceptsPart2(passportText(hgt = "190cm")),
        acceptsPart2(passportText(hgt = "193cm")),
        !acceptsPart2(passportText(hgt = "190in")),
        !acceptsPart2(passportText(hgt = "190")),
        !acceptsPart2(passportText(hgt = "58in")),
        !acceptsPart2(passportText(hgt = "77in")),
        !acceptsPart2(passportText(hgt = "149cm")),
        !acceptsPart2(passportText(hgt = "194cm")),
      )
    },
    test("part2 validates hcl") {
      assertTrue(
        acceptsPart2(passportText(hcl = "#123abc")),
        !acceptsPart2(passportText(hcl = "#123abz")),
        !acceptsPart2(passportText(hcl = "123abc")),
        !acceptsPart2(passportText(hcl = "#123AB")),
        !acceptsPart2(passportText(hcl = "#12345")),
      )
    },
    test("part2 validates ecl") {
      assertTrue(acceptsPart2(passportText(ecl = "brn")), !acceptsPart2(passportText(ecl = "wat")))
    },
    test("part2 validates pid") {
      assertTrue(
        acceptsPart2(passportText(pid = "000000001")),
        !acceptsPart2(passportText(pid = "0123456789")),
        !acceptsPart2(passportText(pid = "12345678")),
      )
    },
    test("part2 ignores cid") {
      val withCid = parse(
        "test",
        "byr:1937 iyr:2017 eyr:2020 hgt:183cm hcl:#123abc ecl:blu pid:000000001 cid:anything",
      )
      assertTrue(withCid.toOption.exists(input => part2(input) == 1))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day04.txt")
        result = part1(input)
      yield assertTrue(result == 202)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day04.txt")
        result = part2(input)
      yield assertTrue(result == 137)
    },
  )
  end spec

end Day04Test
