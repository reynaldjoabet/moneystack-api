package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * @param repayment
  *   None is `annuity`
  */
final case class NewLiability(
    kind: LiabilityKind,
    name: Title,
    currency: CurrencyCode,
    principal: BigDecimal,
    annualRate: BigDecimal,
    termMonths: Int,
    startDate: LocalDate,
    extraMonthlyPayment: Option[BigDecimal],
    securedBy: Option[AltAssetId],
    repayment: Option[Repayment] = None
)
