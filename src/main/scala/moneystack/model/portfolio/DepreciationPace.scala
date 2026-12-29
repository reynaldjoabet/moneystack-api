package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum DepreciationPace(val key: String, val multiplier: BigDecimal) derives CanEqual {

  case Slow    extends DepreciationPace("slow", BigDecimal("0.7"))
  case Average extends DepreciationPace("average", BigDecimal(1))
  case Fast    extends DepreciationPace("fast", BigDecimal("1.3"))

}

object DepreciationPace extends KeyedEnum[DepreciationPace] { def key(a: DepreciationPace) = a.key }
