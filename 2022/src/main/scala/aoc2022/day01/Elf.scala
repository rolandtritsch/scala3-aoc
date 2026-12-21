package aoc2022.day01

/** One Elf's carried food items. */
final case class Elf(calories: Seq[Calorie])
end Elf

/** Total calories carried by one Elf. */
def totalCalories(elf: Elf): Int = elf.calories.map(calorieCount).sum
