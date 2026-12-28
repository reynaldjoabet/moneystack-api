package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.text.{FreeText, Title}

/**
  * The request and response shapes of the investment routes (accounts, catalogue, activities, read
  * models, limits).
  */
object PortfolioApi {

  /**
    * An asset the user follows, with its latest price and how it moved since the quote before; none
    * without quotes.
    */
  final case class WatchedAsset(
      asset: Asset,
      addedAt: Instant,
      price: Option[BigDecimal],
      priceDate: Option[LocalDate],
      changePct: Option[BigDecimal]
  )

  /**
    * `quotes` may hold those of other assets; the two latest of each are enough.
    */
  def watched(asset: Asset, addedAt: Instant, quotes: List[Quote]): WatchedAsset = {
    val ownQuotes = quotes.filter(_.assetId == asset.id).sortBy(_.date).reverse
    val change    = ownQuotes match {
      case lastQuote :: previousQuote :: _ if previousQuote.close > 0 =>
        Some(
          ((lastQuote.close - previousQuote.close) / previousQuote.close * 100)
            .setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
        )
      case _ => None
    }
    WatchedAsset(
      asset,
      addedAt,
      ownQuotes.headOption.map(_.close),
      ownQuotes.headOption.map(_.date),
      change
    )
  }

  final case class NewInvestmentAccount(
      name: Title,
      kind: AccountKind,
      tracking: Option[Tracking],
      currency: CurrencyCode,
      group: Option[Title]
  )

  final case class NewAsset(symbol: Symbol, name: Title, kind: AssetKind, currency: CurrencyCode)

  /**
    * A price of an asset that the request already names.
    */
  final case class ClosePrice(date: LocalDate, close: BigDecimal) derives CanEqual

  /**
    * @param since
    *   the first day to load. None for the last year
    */
  final case class NewPriceSource(
      provider: PriceProvider,
      symbol: ProviderSymbol,
      since: Option[LocalDate]
  )

  /**
    * @param price
    *   in the currency of the asset
    */
  final case class NewPriceAlert(
      assetId: AssetId,
      direction: PriceAlertDirection,
      price: BigDecimal
  )

  /**
    * `symbol` may stand in for `assetId`; an unknown symbol is an error (create the asset first).
    */
  final case class NewActivity(
      accountId: InvestmentAccountId,
      assetId: Option[AssetId],
      symbol: Option[Symbol],
      kind: ActivityType,
      date: LocalDate,
      quantity: Option[BigDecimal],
      unitPrice: Option[BigDecimal],
      amount: Option[BigDecimal],
      fee: Option[BigDecimal],
      currency: CurrencyCode,
      external: Option[Boolean],
      counterAccountId: Option[InvestmentAccountId],
      note: Option[FreeText]
  )

  final case class NewLimit(
      name: Title,
      year: Int,
      limitAmount: BigDecimal,
      currency: CurrencyCode,
      accountIds: List[InvestmentAccountId],
      startDate: Option[LocalDate],
      endDate: Option[LocalDate]
  )

  /**
    * Unknown symbols in an import become new assets of the user, of kind `other`, in the row's
    * currency.
    */
  final case class ActivityImportReport(
      rows: Int,
      imported: Int,
      duplicates: Int,
      createdAssets: List[Symbol],
      errors: List[String]
  )

  final case class Holdings(
      asOf: LocalDate,
      currency: CurrencyCode,
      positions: List[HoldingView],
      cash: BigDecimal,
      investments: BigDecimal,
      total: BigDecimal,
      costBasis: BigDecimal,
      unrealized: BigDecimal
  )

  final case class PerformanceReport(
      currency: CurrencyCode,
      returns: Option[Returns],
      curve: List[ReturnPoint]
  )

  final case class RealizedReport(
      currency: CurrencyCode,
      disposals: List[Disposal],
      proceedsBase: BigDecimal,
      costBase: BigDecimal,
      realizedBase: BigDecimal
  )

  /**
    * Amounts in answers are rounded to cents, half to even.
    */
  def money(x: BigDecimal): BigDecimal = x.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)

}
