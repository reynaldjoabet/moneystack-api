package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText

/**
  * A portfolio event. Amounts are in `currency` (the asset's for trades).
  *
  *   - Buy/Sell: `quantity` at `unitPrice`, plus `fee`.
  *   - Dividend/Interest/Deposit/Withdrawal/Fee/Tax/Credit: `amount` of cash.
  *   - TransferIn/TransferOut: `quantity` at `unitPrice` cost basis for an asset, or `amount` of
  *     cash.
  *   - Split: `amount` is the ratio (2 for a 2-for-1 split).
  *   - Adjustment: signed `quantity` change at no cash cost.
  *
  * @param external
  *   makes a transfer a contribution; without it, a transfer is internal
  * @param counterAccountId
  *   the other side of a transfer
  */
final case class Activity(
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
    importKey: Option[String],
    createdAt: Instant
)
