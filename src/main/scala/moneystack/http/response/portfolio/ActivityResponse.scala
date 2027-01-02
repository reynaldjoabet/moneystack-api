package moneystack.http.response.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{Activity, ActivityId, ActivityType, AssetId, InvestmentAccountId}
import moneystack.model.FreeText

/**
  * An [[Activity]] without the key that recognises a repeated import.
  */
final case class ActivityResponse(
    id: ActivityId,
    accountId: InvestmentAccountId,
    assetId: Option[AssetId],
    kind: ActivityType,
    date: LocalDate,
    quantity: Option[BigDecimal],
    unitPrice: Option[BigDecimal],
    amount: Option[BigDecimal],
    fee: BigDecimal,
    currency: CurrencyCode,
    external: Boolean,
    counterAccountId: Option[InvestmentAccountId],
    note: Option[FreeText],
    createdAt: Instant
)

object ActivityResponse {

  def from(activity: Activity): ActivityResponse = ActivityResponse(
    id = activity.id,
    accountId = activity.accountId,
    assetId = activity.assetId,
    kind = activity.kind,
    date = activity.date,
    quantity = activity.quantity,
    unitPrice = activity.unitPrice,
    amount = activity.amount,
    fee = activity.fee,
    currency = activity.currency,
    external = activity.external,
    counterAccountId = activity.counterAccountId,
    note = activity.note,
    createdAt = activity.createdAt
  )

}
