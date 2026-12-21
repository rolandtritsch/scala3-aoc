package aoc2021.day16

/** An operator packet's operation, selected by its type ID. */
enum OperatorType:
  case Sum, Product, Minimum, Maximum, GreaterThan, LessThan, EqualTo
end OperatorType

/** The type ID that marks a literal value packet; every other type ID is an operator. */
private[day16] val literalTypeId: Int = 4

/** The operation named by each operator type ID. Type ID 4 is the literal type, not an operator. */
private val operatorTypes: Map[Int, OperatorType] = Map(
  0 -> OperatorType.Sum,
  1 -> OperatorType.Product,
  2 -> OperatorType.Minimum,
  3 -> OperatorType.Maximum,
  5 -> OperatorType.GreaterThan,
  6 -> OperatorType.LessThan,
  7 -> OperatorType.EqualTo,
)

/** The operation selected by an operator type ID, or `None` for the literal type ID 4. */
private[day16] def operatorType(typeId: Int): Option[OperatorType] = operatorTypes.get(typeId)
