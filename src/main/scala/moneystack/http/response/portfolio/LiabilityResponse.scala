package moneystack.http.response.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{AltAssetId, Liability, LiabilityId, LiabilityKind, Repayment}
import moneystack.model.Title

/**
  * A [[Liability]] without its owner, who is always the caller.
  */
final case class LiabilityResponse(
    id: LiabilityId,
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
    repayment: Repayment
)

object LiabilityResponse {

  def from(liability: Liability): LiabilityResponse = LiabilityResponse(
    id = liability.id,
    kind = liability.kind,
    name = liability.name,
    currency = liability.currency,
    principal = liability.principal,
    annualRate = liability.annualRate,
    termMonths = liability.termMonths,
    startDate = liability.startDate,
    extraMonthlyPayment = liability.extraMonthlyPayment,
    securedBy = liability.securedBy,
    active = liability.active,
    createdAt = liability.createdAt,
    repayment = liability.repayment
  )

}
