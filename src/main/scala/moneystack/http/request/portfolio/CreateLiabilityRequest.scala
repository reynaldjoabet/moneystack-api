package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

/**
  * @param repayment
  *   None is `annuity`
  */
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
    repayment: Option[Repayment] = None
) {

  def toNewLiability: NewLiability = NewLiability(
    kind = kind,
    name = name,
    currency = currency,
    principal = principal,
    annualRate = annualRate,
    termMonths = termMonths,
    startDate = startDate,
    extraMonthlyPayment = extraMonthlyPayment,
    securedBy = securedBy,
    repayment = repayment
  )

}
