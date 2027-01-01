package moneystack.service.portfolio

import java.time.{LocalDate, YearMonth}

import scala.collection.immutable.{SortedSet, TreeMap}

import zio.*

import moneystack.http.request.portfolio.{
  NetWorthExclusions,
  NewAltAsset,
  NewLiability,
  NewLoanPayment
}
import moneystack.http.response.portfolio.{LoanSchedule, NetWorth, NetWorthLine, NetWorthPoint}
import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, CurrencyCode, FxTable}
import moneystack.model.portfolio.*
import moneystack.model.Period
import moneystack.repository.portfolio.{
  BalanceSheetRepository,
  InvestmentAccountRepository,
  MarketRepository,
  VentureRepository
}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Everything owned less everything owed: investment accounts, property, vehicles and other assets
  * (at the owner's share), venture deals, and amortising loans.
  */
final class NetWorthService(
    portfolio: PortfolioService,
    accounts: InvestmentAccountRepository,
    market: MarketRepository,
    balanceSheet: BalanceSheetRepository,
    ventureRepository: VentureRepository
) {

  def altAssets(owner: Subject): UIO[List[AltAsset]] = balanceSheet.assets(owner)

  def createAltAsset(owner: Subject, newAltAsset: NewAltAsset): IO[PortfolioError, AltAsset] =
    for {
      _ <- check(
             newAltAsset.purchasePrice >= 0 && newAltAsset.acquisitionCosts.forall(_ >= 0),
             PortfolioError.InvalidInput("prices must not be negative")
           )
      _ <- check(
             (newAltAsset.kind == AltAssetKind.Vehicle) == newAltAsset.vehicleClass.isDefined,
             PortfolioError.InvalidInput("vehicles, and only vehicles, take a vehicle class")
           )
      _ <- check(
             newAltAsset.ownershipBps.forall(share => share.value > 0 && share.value <= 10_000),
             PortfolioError.InvalidInput("ownership must be between 1 and 10000 bps")
           )
      id              <- newId
      now             <- Clock.instant
      createdAltAsset <- balanceSheet.createAsset(
                           AltAsset(
                             AltAssetId.assume(id),
                             owner,
                             newAltAsset.kind,
                             newAltAsset.name,
                             newAltAsset.currency,
                             newAltAsset.purchasePrice,
                             newAltAsset.purchaseDate,
                             newAltAsset.ownershipBps.getOrElse(Bps(10_000)),
                             newAltAsset.acquisitionCosts.getOrElse(BigDecimal(0)),
                             newAltAsset.vehicleClass,
                             newAltAsset.vehicleClass.map(_ =>
                               newAltAsset.pace.getOrElse(DepreciationPace.Average)
                             ),
                             newAltAsset.notes,
                             active = true,
                             now
                           )
                         )
    } yield createdAltAsset

  def setAltAssetActive(
      owner: Subject,
      altAssetId: AltAssetId,
      active: Boolean
  ): UIO[Option[AltAsset]] =
    balanceSheet.setAssetActive(owner, altAssetId, active)

  def addValuation(owner: Subject, valuation: AltValuation): IO[PortfolioError, AltValuation] =
    for {
      altAssets <- balanceSheet.assets(owner)
      _         <- check(
             altAssets.exists(_.id == valuation.assetId),
             PortfolioError.AltAssetNotFound(valuation.assetId)
           )
      _ <-
        check(valuation.value >= 0, PortfolioError.InvalidInput("a valuation must not be negative"))
      _ <- balanceSheet.upsertValuation(owner, valuation)
    } yield valuation

  def liabilities(owner: Subject): UIO[List[Liability]] = balanceSheet.liabilities(owner)

  def createLiability(owner: Subject, newLiability: NewLiability): IO[PortfolioError, Liability] =
    for {
      _ <- check(
             isPositiveAmount(newLiability.principal),
             PortfolioError.InvalidInput("the principal must be positive")
           )
      _ <- check(
             isYearlyRate(newLiability.annualRate),
             PortfolioError.InvalidInput("the annual rate is a fraction between 0 and 1")
           )
      _ <- check(
             newLiability.termMonths >= 1 && newLiability.termMonths <= 600,
             PortfolioError.InvalidInput("the term must be 1 to 600 months")
           )
      _ <- check(
             newLiability.extraMonthlyPayment.forall(_ >= 0),
             PortfolioError.InvalidInput("extra payments must not be negative")
           )
      altAssets <- balanceSheet.assets(owner)
      _         <- ZIO.foreachDiscard(newLiability.securedBy)(id =>
             found(altAssets.find(_.id == id), PortfolioError.AltAssetNotFound(id))
           )
      id               <- newId
      now              <- Clock.instant
      createdLiability <- balanceSheet.createLiability(
                            Liability(
                              LiabilityId.assume(id),
                              owner,
                              newLiability.kind,
                              newLiability.name,
                              newLiability.currency,
                              newLiability.principal,
                              newLiability.annualRate,
                              newLiability.termMonths,
                              newLiability.startDate,
                              newLiability.extraMonthlyPayment.getOrElse(BigDecimal(0)),
                              newLiability.securedBy,
                              active = true,
                              now,
                              newLiability.repayment.getOrElse(Repayment.Annuity)
                            )
                          )
    } yield createdLiability

  def setLiabilityActive(
      owner: Subject,
      liabilityId: LiabilityId,
      active: Boolean
  ): UIO[Option[Liability]] =
    balanceSheet.setLiabilityActive(owner, liabilityId, active)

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
      _ <- balanceSheet.upsertStatement(owner, statement)
    } yield statement

  private def liability(owner: Subject, liabilityId: LiabilityId): IO[PortfolioError, Liability] =
    balanceSheet
      .liabilities(owner)
      .flatMap(liabilities =>
        found(liabilities.find(_.id == liabilityId), PortfolioError.LiabilityNotFound(liabilityId))
      )

  /**
    * A loan's recorded payments, oldest first.
    */
  def payments(owner: Subject, liabilityId: LiabilityId): IO[PortfolioError, List[LoanPayment]] =
    liability(owner, liabilityId) *> balanceSheet
      .payments(owner)
      .map(_.filter(_.liabilityId == liabilityId))

  /**
    * Records a payment. From the first one on, the balance follows recorded payments instead of the
    * schedule.
    */
  def addPayment(
      owner: Subject,
      liabilityId: LiabilityId,
      newLoanPayment: NewLoanPayment
  ): IO[PortfolioError, LoanPayment] =
    for {
      loan <- liability(owner, liabilityId)
      _    <- check(
             !newLoanPayment.date.isBefore(loan.startDate),
             PortfolioError.InvalidInput("the payment is before the loan starts")
           )
      paymentId           <- newId
      now                 <- Clock.instant
      recordedLoanPayment <- balanceSheet.addPayment(owner, liabilityId) { (statements, payments) =>
                               val owed = Amortization.owedBefore(
                                 loan,
                                 statements,
                                 newLoanPayment.date,
                                 payments
                               )
                               Amortization
                                 .splitPayment(
                                   loan,
                                   owed,
                                   newLoanPayment.amount,
                                   newLoanPayment.principal,
                                   newLoanPayment.interest,
                                   newLoanPayment.fees
                                 )
                                 .map((principal, interest, fees) =>
                                   LoanPayment(
                                     LoanPaymentId.assume(paymentId),
                                     liabilityId,
                                     newLoanPayment.date,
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
    } yield recordedLoanPayment

  def deletePayment(
      owner: Subject,
      liabilityId: LiabilityId,
      paymentId: LoanPaymentId
  ): IO[PortfolioError, Unit] =
    balanceSheet
      .deletePayment(owner, liabilityId, paymentId)
      .flatMap(deleted => check(deleted, PortfolioError.LoanPaymentNotFound(paymentId)))

  def schedule(owner: Subject, liabilityId: LiabilityId): IO[PortfolioError, LoanSchedule] =
    liability(owner, liabilityId).map { loan =>
      val loanInstallments = Amortization.forLiability(loan)
      LoanSchedule(
        loan,
        Amortization.monthlyPayment(loan),
        money(loanInstallments.map(_.interest).sum),
        loanInstallments.lastOption.map(_.date),
        loanInstallments
      )
    }

  /**
    * The payments of `owner`'s active loans due from `from` until `until`, first due first.
    */
  def upcomingPayments(
      owner: Subject,
      from: LocalDate,
      until: LocalDate
  ): UIO[List[UpcomingLoanPayment]] =
    (balanceSheet.liabilities(owner) <&> balanceSheet.statements(owner) <&> balanceSheet.payments(
      owner
    )).map { (liabilities, statements, payments) =>
      val statementsOf = statements.groupBy(_.liabilityId)
      val paymentsOf   = payments.groupBy(_.liabilityId)
      liabilities
        .flatMap(loan =>
          Amortization.upcoming(
            loan,
            statementsOf.getOrElse(loan.id, Nil),
            paymentsOf.getOrElse(loan.id, Nil),
            from,
            until
          )
        )
        .sortBy(payment => (payment.due, payment.name: String, payment.liabilityId.value))
    }

  private final case class BalanceSheetParts(
      altAssets: List[AltAsset],
      valuations: Map[AltAssetId, List[AltValuation]],
      liabilities: List[Liability],
      statements: Map[LiabilityId, List[LiabilityStatement]],
      payments: Map[LiabilityId, List[LoanPayment]],
      ventures: List[VentureValues],
      fx: FxTable
  )

  /**
    * @param values
    *   what the deal is worth from each of these days on
    */
  private final case class VentureValues(
      ventureDeal: VentureDeal,
      values: TreeMap[LocalDate, BigDecimal]
  ) {

    def on(date: LocalDate): BigDecimal =
      values
        .get(date)
        .orElse(values.maxBefore(date).map((_, amount) => amount))
        .getOrElse(BigDecimal(0))

  }

  private def ventures(owner: Subject): UIO[List[VentureValues]] =
    (ventureRepository.deals(owner) <&> ventureRepository.events(owner)).map {
      (ventureDeals, ventureEvents) =>
        val eventsOf = ventureEvents.groupBy(_.dealId)
        ventureDeals.map { ventureDeal =>
          val positions = VenturePosition.opening(ventureDeal) ::
            VenturePosition
              .afterEach(ventureDeal, eventsOf.getOrElse(ventureDeal.id, Nil))
              .map(_.position)
          // The last one of a day stays
          VentureValues(
            ventureDeal,
            TreeMap.from(positions.map(position => position.date -> position.value))
          )
        }
    }

  private def parts(
      owner: Subject,
      base: CurrencyCode,
      period: Period,
      without: NetWorthExclusions
  ): UIO[BalanceSheetParts] =
    (balanceSheet.assets(owner) <&> balanceSheet.valuations(owner) <&> balanceSheet.liabilities(
      owner
    ) <&>
      balanceSheet.statements(owner) <&> balanceSheet.payments(owner) <&>
      (if (without.ventures) ZIO.succeed(Nil) else ventures(owner))).flatMap(
      (altAssets, valuations, liabilities, statements, payments, ventures) =>
        market
          .fxRates(
            base,
            altAssets.map(_.currency) ++ liabilities.map(_.currency) ++
              ventures.map(_.ventureDeal.currency),
            period
          )
          .map(fxTable =>
            BalanceSheetParts(
              altAssets.filter(asset => asset.active && !without.altAssetKinds(asset.kind)),
              valuations.groupBy(_.assetId),
              liabilities.filter(_.active),
              statements.groupBy(_.liabilityId),
              payments.groupBy(_.liabilityId),
              ventures,
              fxTable
            )
          )
    )

  private def otherLines(
      parts: BalanceSheetParts,
      base: CurrencyCode,
      date: LocalDate
  ): IO[PortfolioError, (List[NetWorthLine], List[NetWorthLine])] =
    for {
      ownedLines <- ZIO.foreach(parts.altAssets)(altAsset =>
                      fromEither(
                        parts.fx.convert(
                          Depreciation.assetValue(
                            altAsset,
                            parts.valuations.getOrElse(altAsset.id, Nil),
                            date
                          ),
                          altAsset.currency,
                          base,
                          date
                        )
                      ).map(value =>
                        NetWorthLine(
                          altAsset.id.value,
                          altAsset.name,
                          altAsset.kind.key,
                          money(value)
                        )
                      )
                    )
      ventureLines <- ZIO.foreach(parts.ventures)(venture =>
                        fromEither(
                          parts.fx
                            .convert(venture.on(date), venture.ventureDeal.currency, base, date)
                        ).map(value =>
                          NetWorthLine(
                            venture.ventureDeal.id.value,
                            venture.ventureDeal.name,
                            NetWorthExclusions.Venture,
                            money(value)
                          )
                        )
                      )
      owed <- ZIO.foreach(parts.liabilities)(loan =>
                fromEither(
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
                  .map(value => NetWorthLine(loan.id.value, loan.name, loan.kind.key, money(value)))
              )
    } yield (
      (ownedLines ++ ventureLines).filter(_.value.signum != 0),
      owed.filter(_.value.signum != 0)
    )

  /**
    * Without what is in `without`; the loans that paid for it stay.
    */
  def netWorthOn(
      owner: Subject,
      asOf: LocalDate,
      base: CurrencyCode,
      without: NetWorthExclusions = NetWorthExclusions.none
  ): IO[PortfolioError, NetWorth] =
    for {
      values              <- portfolio.accountValues(owner, asOf, base)
      investmentAccounts  <- accounts.list(owner)
      otherParts          <- parts(owner, base, Period(asOf, asOf), without)
      (ownedLines, owing) <- otherLines(otherParts, base, asOf)
    } yield {
      val accountLines = investmentAccounts
        .filter(account => values.get(account.id).exists(_.signum != 0))
        .map(investmentAccount =>
          NetWorthLine(
            investmentAccount.id.value,
            investmentAccount.name,
            investmentAccount.kind.key,
            money(values(investmentAccount.id))
          )
        )
      val assets = accountLines.map(_.value).sum + ownedLines.map(_.value).sum
      val owed   = owing.map(_.value).sum
      NetWorth(
        asOf,
        base,
        accountLines,
        ownedLines,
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
      without: NetWorthExclusions = NetWorthExclusions.none
  ): IO[PortfolioError, List[NetWorthPoint]] =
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
      otherParts <- parts(owner, base, Period(from, to), without)
      points     <- ZIO.foreach(dates) { date =>
                  otherLines(otherParts, base, date).map { (ownedLines, owing) =>
                    val investments = totals.getOrElse(date, BigDecimal(0))
                    val otherAssets = ownedLines.map(_.value).sum
                    val liabilities = owing.map(_.value).sum
                    NetWorthPoint(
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

  val layer: URLayer[
    PortfolioService & InvestmentAccountRepository & MarketRepository & BalanceSheetRepository &
      VentureRepository,
    NetWorthService
  ] = ZLayer.derive[NetWorthService]

}
