package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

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
