package moneystack.service.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

class WatchedAssetSuite extends munit.FunSuite {

  test("a watched asset shows its latest price and the change since the quote before") {
    val asset = Asset(
      AssetId.assume(UUID.randomUUID()),
      Symbol("ACME"),
      Title("Acme"),
      AssetKind.Equity,
      CurrencyCode.USD,
      Instant.EPOCH,
      shared = true
    )
    def quote(day: Int, price: Int) = Quote(asset.id, LocalDate.of(2026, 1, day), BigDecimal(price))
    val watched                     = PortfolioService.watched(asset, Instant.EPOCH, List(quote(2, 100), quote(5, 110)))
    assertEquals(
      (watched.price, watched.priceDate, watched.changePct),
      (Some(BigDecimal(110)), Some(LocalDate.of(2026, 1, 5)), Some(BigDecimal("10.00")))
    )
    assertEquals(PortfolioService.watched(asset, Instant.EPOCH, Nil).price, None)
  }

}
