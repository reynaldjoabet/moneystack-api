package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class CreateLiabilityRequest(
    kind: LiabilityKind,
    name: Title,
    currency: CurrencyCode,
    principal: BigDecimal,
    annualRate: BigDecimal,
    termMonths: Int,
    startDate: LocalDate,
    extraMonthlyPayment: Option[BigDecimal],
    securedBy: Option[AltAssetId],
    /**
      * `annuity` unless given.
      */
    repayment: Option[Repayment] = None
)
