package moneystack.model.portfolio

import java.time.LocalDate

final case class LiabilityStatement(liabilityId: LiabilityId, date: LocalDate, balance: BigDecimal)
