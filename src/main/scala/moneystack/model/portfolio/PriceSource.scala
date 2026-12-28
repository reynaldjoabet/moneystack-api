package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.KeyedEnum

/**
  * Who publishes prices that we can load.
  */
enum PriceProvider(val key: String) derives CanEqual {

  /**
    * Shares, funds, bonds, metals, indexes and currencies of most exchanges.
    */
  case Yahoo extends PriceProvider("yahoo")

  /**
    * Crypto currencies.
    */
  case CoinGecko extends PriceProvider("coingecko")

}

object PriceProvider extends KeyedEnum[PriceProvider] { def key(a: PriceProvider) = a.key }

/**
  * Why the last try to load the prices of an asset failed.
  */
enum PriceProblem(val key: String) derives CanEqual {

  case UnknownSymbol extends PriceProblem("unknown_symbol")

  /**
    * The provider has the asset in another currency than ours.
    */
  case OtherCurrency extends PriceProblem("other_currency")

  /**
    * The provider was down, refused, or sent something that we don't know.
    */
  case NoAnswer extends PriceProblem("no_answer")

}

object PriceProblem extends KeyedEnum[PriceProblem] { def key(a: PriceProblem) = a.key }

/**
  * Where the prices of an asset are loaded from every day.
  *
  * @param since
  *   the first day to load
  * @param checkedAt
  *   the last try. None before the first one
  * @param loadedUntil
  *   the newest day that was loaded
  * @param problem
  *   why the last try failed, or None if it did not
  */
final case class PriceSource(
    assetId: AssetId,
    provider: PriceProvider,
    providerSymbol: ProviderSymbol,
    since: LocalDate,
    checkedAt: Option[Instant],
    loadedUntil: Option[LocalDate],
    problem: Option[PriceProblem]
)

/**
  * The prices that a run of the job asks for once, even if many users have added the same asset.
  *
  * @param from
  *   the first day that one of these assets needs
  */
final case class PriceRequest(
    provider: PriceProvider,
    providerSymbol: ProviderSymbol,
    currency: CurrencyCode,
    from: LocalDate
)
