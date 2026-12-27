package moneystack.service.portfolio

import java.util.UUID

import zio.*

import moneystack.model.portfolio.PortfolioError

/**
  * The small steps the portfolio services are written in.
  */
private[service] object Checks {

  inline def check(ok: Boolean, err: => PortfolioError): IO[PortfolioError, Unit] =
    if (ok) ZIO.unit else ZIO.fail(err)

  inline def found[A](value: Option[A], err: => PortfolioError): IO[PortfolioError, A] =
    ZIO.fromOption(value).orElseFail(err)

  /**
    * A domain result that is already computed.
    */
  inline def from[A](result: Either[PortfolioError, A]): IO[PortfolioError, A] =
    ZIO.fromEither(result)

  /**
    * Still positive once it is rounded to the 6 decimals that amounts are stored with.
    */
  def isPositiveAmount(amount: BigDecimal): Boolean =
    amount.setScale(6, BigDecimal.RoundingMode.HALF_UP) > 0

  /**
    * From 0 to less than 1, also once it is rounded to the 10 decimals that rates are stored with.
    */
  def isYearlyRate(rate: BigDecimal): Boolean =
    rate >= 0 && rate.setScale(10, BigDecimal.RoundingMode.HALF_UP) < 1

  /**
    * A new row id.
    */
  val uuid: UIO[UUID] = ZIO.succeed(UUID.randomUUID())

}
