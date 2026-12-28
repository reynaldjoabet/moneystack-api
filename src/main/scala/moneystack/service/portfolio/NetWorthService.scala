package moneystack.service.portfolio

import java.time.{LocalDate, YearMonth}

import scala.collection.immutable.SortedSet

import zio.{Schedule as _, *}

import moneystack.model.money.{Bps, CurrencyCode, FxTable}
import moneystack.model.portfolio.*
import moneystack.model.portfolio.PortfolioApi.money
import moneystack.repository.portfolio.{
  BalanceSheetRepository,
  InvestmentAccountRepository,
  MarketRepository
}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Everything owned less everything owed: investment accounts, property, vehicles and other assets
  * (at the owner's share), and amortising loans.
  */
final class NetWorthService(
    portfolio: PortfolioService,
    accounts: InvestmentAccountRepository,
    market: MarketRepository,
    balanceSheet: BalanceSheetRepository
) {

  import NetWorthService.*

  def altAssets(owner: Subject): UIO[List[AltAsset]] = balanceSheet.assets(owner)

  def createAltAsset(owner: Subject, request: NewAltAsset): IO[PortfolioError, AltAsset] =
    for {
      _ <- check(
             request.purchasePrice >= 0 && request.acquisitionCosts.forall(_ >= 0),
             PortfolioError.InvalidInput("prices must not be negative")
           )
      _ <- check(
             (request.kind == AltAssetKind.Vehicle) == request.vehicleClass.isDefined,
             PortfolioError.InvalidInput("vehicles, and only vehicles, take a vehicle class")
           )
      _ <- check(
             request.ownershipBps.forall(share => share.value > 0 && share.value <= 10_000),
             PortfolioError.InvalidInput("ownership must be between 1 and 10000 bps")
           )
      id      <- uuid
      now     <- Clock.instant
      created <- balanceSheet.createAsset(
                   AltAsset(
                     AltAssetId.assume(id),
                     owner,
                     request.kind,
                     request.name,
                     request.currency,
                     request.purchasePrice,
                     request.purchaseDate,
                     request.ownershipBps.getOrElse(Bps(10_000)),
                     request.acquisitionCosts.getOrElse(BigDecimal(0)),
                     request.vehicleClass,
                     request.vehicleClass.map(_ =>
                       request.pace.getOrElse(DepreciationPace.Average)
                     ),
                     request.notes,
                     active = true,
                     now
                   )
                 )
    } yield created

  def setAltAssetActive(owner: Subject, id: AltAssetId, active: Boolean): UIO[Option[AltAsset]] =
    balanceSheet.setAssetActive(owner, id, active)

  def addValuation(owner: Subject, valuation: AltValuation): IO[PortfolioError, AltValuation] =
    for {
      assets <- balanceSheet.assets(owner)
      _      <- check(
             assets.exists(_.id == valuation.assetId),
             PortfolioError.AltAssetNotFound(valuation.assetId)
           )
      _ <-
        check(valuation.value >= 0, PortfolioError.InvalidInput("a valuation must not be negative"))
      _ <- balanceSheet.upsertValuation(valuation)
    } yield valuation

  def liabilities(owner: Subject): UIO[List[Liability]] = balanceSheet.liabilities(owner)

  def createLiability(owner: Subject, request: NewLiability): IO[PortfolioError, Liability] =
    for {
      _ <- check(
             isPositiveAmount(request.principal),
             PortfolioError.InvalidInput("the principal must be positive")
           )
      _ <- check(
             isYearlyRate(request.annualRate),
             PortfolioError.InvalidInput("the annual rate is a fraction between 0 and 1")
           )
      _ <- check(
             request.termMonths >= 1 && request.termMonths <= 600,
             PortfolioError.InvalidInput("the term must be 1 to 600 months")
           )
      _ <- check(
             request.extraMonthlyPayment.forall(_ >= 0),
             PortfolioError.InvalidInput("extra payments must not be negative")
           )
      assets <- balanceSheet.assets(owner)
      _      <- ZIO.foreachDiscard(request.securedBy)(id =>
             found(assets.find(_.id == id), PortfolioError.AltAssetNotFound(id))
           )
      id      <- uuid
      now     <- Clock.instant
      created <- balanceSheet.createLiability(
                   Liability(
                     LiabilityId.assume(id),
                     owner,
                     request.kind,
                     request.name,
                     request.currency,
                     request.principal,
                     request.annualRate,
                     request.termMonths,
                     request.startDate,
                     request.extraMonthlyPayment.getOrElse(BigDecimal(0)),
                     request.securedBy,
                     active = true,
                     now,
                     request.repayment.getOrElse(Repayment.Annuity)
                   )
                 )
    } yield created

  def setLiabilityActive(owner: Subject, id: LiabilityId, active: Boolean): UIO[Option[Liability]] =
    balanceSheet.setLiabilityActive(owner, id, active)

  def addStatement(
      owner: Subject,
      statement: LiabilityStatement
  ): IO[PortfolioError, LiabilityStatement] =
    for {
      liabilities <- balanceSheet.liabilities(owner)
      _           <- check(
             liabilities.exists(_.id == statement.liabilityId),
             PortfolioError.LiabilityNotFound(statement.liabilityId)
           )
      _ <-
        check(statement.balance >= 0, PortfolioError.InvalidInput("a balance must not be negative"))
      _ <- balanceSheet.upsertStatement(statement)
    } yield statement

  private def liability(owner: Subject, id: LiabilityId): IO[PortfolioError, Liability] =
    balanceSheet
      .liabilities(owner)
      .flatMap(liabilities =>
        found(liabilities.find(_.id == id), PortfolioError.LiabilityNotFound(id))
      )

  /**
    * A loan's recorded payments, oldest first.
    */
  def payments(owner: Subject, id: LiabilityId): IO[PortfolioError, List[LoanPayment]] =
    liability(owner, id) *> balanceSheet.payments(owner).map(_.filter(_.liabilityId == id))

  /**
    * Records a payment. From the first one on, the balance follows recorded payments instead of the
    * schedule.
    */
  def addPayment(
      owner: Subject,
      id: LiabilityId,
      request: NewLoanPayment
  ): IO[PortfolioError, LoanPayment] =
    for {
      loan <- liability(owner, id)
      _    <- check(
             !request.date.isBefore(loan.startDate),
             PortfolioError.InvalidInput("the payment is before the loan starts")
           )
      paymentId <- uuid
      now       <- Clock.instant
      recorded  <- balanceSheet.addPayment(id) { (statements, payments) =>
                    val owed = Amortization.owedBefore(loan, statements, request.date, payments)
                    Amortization
                      .split(
                        loan,
                        owed,
                        request.amount,
                        request.principal,
                        request.interest,
                        request.fees
                      )
                      .map((principal, interest, fees) =>
                        LoanPayment(
                          LoanPaymentId.assume(paymentId),
                          id,
                          request.date,
                          principal,
                          interest,
                          fees,
                          now
                        )
                      )
                      .toRight(
                        PortfolioError.InvalidInput(
                          s"principal, interest and fees must not be negative, add up to the amount, and pay at most the $owed owed"
                        )
                      )
                  }
    } yield recorded

  def deletePayment(
      owner: Subject,
      id: LiabilityId,
      payment: LoanPaymentId
  ): IO[PortfolioError, Unit] =
    balanceSheet
      .deletePayment(owner, id, payment)
      .flatMap(deleted => check(deleted, PortfolioError.LoanPaymentNotFound(payment)))

  def schedule(owner: Subject, id: LiabilityId): IO[PortfolioError, Schedule] =
    liability(owner, id).map { loan =>
      val rows = Amortization.forLiability(loan)
      Schedule(
        loan,
        Amortization.monthlyPayment(loan),
        money(rows.map(_.interest).sum),
        rows.lastOption.map(_.date),
        rows
      )
    }

  private final case class Parts(
      altAssets: List[AltAsset],
      valuations: Map[AltAssetId, List[AltValuation]],
      liabilities: List[Liability],
      statements: Map[LiabilityId, List[LiabilityStatement]],
      payments: Map[LiabilityId, List[LoanPayment]],
      fx: FxTable
  )

  /**
    * Leaves out assets of the kinds in `without`.
    */
  private def parts(owner: Subject, base: CurrencyCode, without: Set[AltAssetKind]): UIO[Parts] =
    (balanceSheet.assets(owner) <&> balanceSheet.valuations(owner) <&> balanceSheet.liabilities(
      owner
    ) <&>
      balanceSheet.statements(owner) <&> balanceSheet.payments(owner)).flatMap(
      (assets, valuations, liabilities, statements, payments) =>
        market
          .fxRates(base, assets.map(_.currency) ++ liabilities.map(_.currency))
          .map(rates =>
            Parts(
              assets.filter(asset => asset.active && !without(asset.kind)),
              valuations.groupBy(_.assetId),
              liabilities.filter(_.active),
              statements.groupBy(_.liabilityId),
              payments.groupBy(_.liabilityId),
              FxTable(rates)
            )
          )
    )

  private def otherLines(
      parts: Parts,
      base: CurrencyCode,
      date: LocalDate
  ): IO[PortfolioError, (List[Line], List[Line])] =
    for {
      owned <- ZIO.foreach(parts.altAssets)(asset =>
                 from(
                   parts.fx.convert(
                     assetValue(asset, parts.valuations.getOrElse(asset.id, Nil), date),
                     asset.currency,
                     base,
                     date
                   )
                 ).map(value => Line(asset.id.value, asset.name, asset.kind.key, money(value)))
               )
      owed <- ZIO.foreach(parts.liabilities)(loan =>
                from(
                  parts.fx.convert(
                    Amortization.balanceOn(
                      loan,
                      parts.statements.getOrElse(loan.id, Nil),
                      date,
                      parts.payments.getOrElse(loan.id, Nil)
                    ),
                    loan.currency,
                    base,
                    date
                  )
                )
                  .map(value => Line(loan.id.value, loan.name, loan.kind.key, money(value)))
              )
    } yield (owned.filter(_.value != 0), owed.filter(_.value != 0))

  /**
    * Without the other assets of the kinds in `without`; the loans that paid for them stay.
    */
  def netWorth(
      owner: Subject,
      asOf: LocalDate,
      base: CurrencyCode,
      without: Set[AltAssetKind] = Set.empty
  ): IO[PortfolioError, NetWorth] =
    for {
      values             <- portfolio.accountValues(owner, asOf, base)
      investmentAccounts <- accounts.list(owner)
      otherParts         <- parts(owner, base, without)
      (owned, owing)     <- otherLines(otherParts, base, asOf)
    } yield {
      val accountLines = investmentAccounts
        .filter(account => values.get(account.id).exists(_ != 0))
        .map(account =>
          Line(account.id.value, account.name, account.kind.key, money(values(account.id)))
        )
      val assets = accountLines.map(_.value).sum + owned.map(_.value).sum
      val owed   = owing.map(_.value).sum
      NetWorth(
        asOf,
        base,
        accountLines,
        owned,
        owing,
        money(assets),
        money(owed),
        money(assets - owed)
      )
    }

  /**
    * Month-end points from `from` to `to`, plus `to` itself.
    */
  def history(
      owner: Subject,
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode,
      without: Set[AltAssetKind] = Set.empty
  ): IO[PortfolioError, List[Point]] =
    for {
      _    <- check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))
      dates =
        (Iterator
          .iterate(YearMonth.from(from))(_.plusMonths(1))
          .takeWhile(!_.isAfter(YearMonth.from(to)))
          .map(_.atEndOfMonth)
          .filter(date => !date.isAfter(to))
          .toList :+ to).distinct
      totals     <- portfolio.totalsOn(owner, SortedSet.from(dates), base)
      otherParts <- parts(owner, base, without)
      points     <- ZIO.foreach(dates) { date =>
                  otherLines(otherParts, base, date).map { (owned, owing) =>
                    val investments = totals.getOrElse(date, BigDecimal(0))
                    val otherAssets = owned.map(_.value).sum
                    val liabilities = owing.map(_.value).sum
                    Point(
                      date,
                      money(investments),
                      money(otherAssets),
                      money(liabilities),
                      money(investments + otherAssets - liabilities)
                    )
                  }
                }
    } yield points

}

object NetWorthService {

  export moneystack.model.portfolio.NetWorthApi.*

  val layer: URLayer[
    PortfolioService & InvestmentAccountRepository & MarketRepository & BalanceSheetRepository,
    NetWorthService
  ] = ZLayer.derive[NetWorthService]

}
