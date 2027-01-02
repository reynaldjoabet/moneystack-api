package moneystack.model.portfolio

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.LocalDate
import java.util.HexFormat

import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText

/**
  * One parsed activity row.
  *
  * @param symbol
  *   resolved to an asset by the service
  */
final case class ActivityCsvRow(
    line: Int,
    date: LocalDate,
    kind: ActivityType,
    symbol: Option[Symbol],
    quantity: Option[BigDecimal],
    unitPrice: Option[BigDecimal],
    amount: Option[BigDecimal],
    fee: BigDecimal,
    currency: CurrencyCode,
    external: Boolean,
    note: Option[FreeText]
) {

  /**
    * Stable per account, so re-importing the same file adds nothing.
    */
  def key(investmentAccountId: InvestmentAccountId): String = {
    val raw = List(
      investmentAccountId.value.toString,
      date.toString,
      kind.key,
      symbol.fold("")(identity),
      quantity.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      unitPrice.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      amount.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      fee.bigDecimal.stripTrailingZeros.toPlainString,
      currency
    ).mkString("|")
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(raw.getBytes(UTF_8)))
  }

}
