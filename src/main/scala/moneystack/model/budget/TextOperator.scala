package moneystack.model.budget

import moneystack.model.KeyedEnum

enum TextOperator(val key: String) derives CanEqual {

  case ContainsAny    extends TextOperator("contains_any")
  case NotContainsAny extends TextOperator("not_contains_any")
  case StartsWithAny  extends TextOperator("starts_with_any")
  case EndsWithAny    extends TextOperator("ends_with_any")
  case EqualsAny      extends TextOperator("equals_any")
  case IsEmpty        extends TextOperator("is_empty")

}

object TextOperator extends KeyedEnum[TextOperator] { def key(a: TextOperator) = a.key }
