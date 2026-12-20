package aoc2020.day21

import aoc2020.util.AocError
import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "mxmxvkd kfcds sqjhc nhms (contains dairy, fish)",
    "trh fvjkl sbzzf mxmxvkd (contains dairy)",
    "sqjhc fvjkl (contains soy)",
    "sqjhc mxmxvkd sbzzf (contains fish)",
  ).mkString("\n")

  private val exampleDangerous: String = "mxmxvkd,sqjhc,fvjkl"

  def spec: Spec[Any, AocError] = suite("Day21")(
    test("parse reads ingredients and listed allergens") {
      val parsed = parse("test", example)
      val firstFood = parsed.toOption.flatMap(_.foods.headOption)
        .map(food => (food.ingredients.map(ingredientValue), food.allergens.map(allergenValue)))
      val expected = Some((Seq("mxmxvkd", "kfcds", "sqjhc", "nhms"), Seq("dairy", "fish")))
      assertTrue(firstFood == expected)
    },
    test("parse accepts a food with no listed allergens") {
      val parsed = parse("test", "abc def")
      val foods = parsed.toOption.map(_.foods.map(food =>
        (food.ingredients.map(ingredientValue), food.allergens.map(allergenValue))
      ))
      assertTrue(foods == Some(Seq((Seq("abc", "def"), Seq.empty[String]))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "a b\n\nc d").isLeft)),
    test("parse rejects a missing closing parenthesis") {
      assertTrue(parse("test", "a b (contains soy").isLeft)
    },
    test("parse rejects an empty allergen entry") {
      assertTrue(parse("test", "a b (contains soy,)").isLeft)
    },
    test("validate rejects an allergen with no shared ingredient") {
      val parsed = parse("test", "a b (contains soy)\nc d (contains soy)")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 5))
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.flatMap(part2) == Some(exampleDangerous))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day21.txt")
        result = part1(input)
      yield assertTrue(result == 2584)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day21.txt")
        result = part2(input)
      yield assertTrue(result == Some("fqhpsl,zxncg,clzpsl,zbbnj,jkgbvlxh,dzqc,ppj,glzb"))
    },
  )
  end spec

end Day21Test
