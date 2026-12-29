package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

/**
  * A payment as it was made. Only `principal` lowers the loan; interest and fees are its cost.
  */
final case class LoanPayment(
    id: LoanPaymentId,
    liabilityId: LiabilityId,
    date: LocalDate,
    principal: BigDecimal,
    interest: BigDecimal,
    fees: BigDecimal,
    createdAt: Instant
)
