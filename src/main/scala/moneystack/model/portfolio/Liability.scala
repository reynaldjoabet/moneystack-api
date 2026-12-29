package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * An amortising loan: `principal` at `annualRate` over `termMonths` from `startDate`, with
  * optional extra monthly principal. Manual balance statements, when present, override the schedule
  * from their date on, and recorded payments replace it (see `Amortization.balanceOn`).
  */
final case class Liability(
    id: LiabilityId,
    ownerId: Subject,
    kind: LiabilityKind,
    name: Title,
    currency: CurrencyCode,
    principal: BigDecimal,
    annualRate: BigDecimal,
    termMonths: Int,
    startDate: LocalDate,
    extraMonthlyPayment: BigDecimal,
    securedBy: Option[AltAssetId],
    active: Boolean,
    createdAt: Instant,
    repayment: Repayment = Repayment.Annuity
)
