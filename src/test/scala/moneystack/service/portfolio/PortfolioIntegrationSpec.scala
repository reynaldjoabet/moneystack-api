package moneystack.service.portfolio

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.error.PortfolioError
import moneystack.model.money.{Bps, CurrencyCode, FxQuote}
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.testkit.{PortfolioServices, TestServices}
import resourceserver.model.jose.Subject

/**
  * The portfolio module over Postgres: activities replayed into holdings, imports once, and owners
  * kept apart.
  */
object PortfolioIntegrationSpec extends ZIOSpecDefault {

  private val usd                        = CurrencyCode.USD
  private val eur                        = CurrencyCode.EUR
  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)

  private val portfolio = ZIO.serviceWith[PortfolioServices](_.portfolio)

  private def account(owner: Subject, name: Title) =
    portfolio.flatMap(
      _.createAccount(
        owner,
        NewInvestmentAccount(
          name,
          AccountKind.Brokerage,
          Some(Tracking.Activities),
          usd,
          None
        )
      )
    )

  private def asset(symbol: Symbol, assetKind: AssetKind, currency: CurrencyCode) =
    portfolio.flatMap(
      _.createSharedAsset(NewAsset(symbol, Title("Asset"), assetKind, currency))
    )

  private def activity(
      investmentAccount: InvestmentAccount,
      activityType: ActivityType,
      date: LocalDate,
      asset: Option[Asset] = None,
      quantity: Option[String] = None,
      price: Option[String] = None,
      amount: Option[String] = None,
      fee: Option[String] = None
  ) =
    SaveActivity(
      investmentAccount.id,
      asset.map(_.id),
      None,
      activityType,
      date,
      quantity.map(BigDecimal(_)),
      price.map(BigDecimal(_)),
      amount.map(BigDecimal(_)),
      fee.map(BigDecimal(_)),
      asset.fold(usd)(_.currency),
      None,
      None,
      None
    )

  private val csv =
    """date,type,symbol,quantity,unit_price,amount,currency
      |2026-03-01,deposit,,,,5000,USD
      |2026-03-02,buy,NVDA,10,120,,USD
      |2026-03-03,dividend,NVDA,,,4,USD
      |""".stripMargin

  def spec = suite("portfolio, over Postgres")(
    test("a brokerage account end to end: activities, holdings, performance, income, realised gains, allocation") {
      val testUser = newUser
      for {
        portfolio         <- portfolio
        investmentAccount <- account(testUser, Title("Brokerage"))
        aapl              <- asset(Symbol("AAPL"), AssetKind.Equity, usd)
        vwce              <- asset(Symbol("VWCE.DE"), AssetKind.Etf, eur)
        _                 <- portfolio.classifyShared(
               vwce.id,
               Taxonomy.Region,
               List(Title("US") -> Bps(6000), Title("Europe") -> Bps(4000))
             )
        _ <- portfolio.addFxRates(List(FxQuote(eur, usd, date(1, 1), BigDecimal("1.10"))))
        _ <- portfolio.addSharedQuotes(
               List(
                 Quote(aapl.id, date(1, 2), BigDecimal(150)),
                 Quote(aapl.id, date(1, 31), BigDecimal(180)),
                 Quote(vwce.id, date(1, 3), BigDecimal(100)),
                 Quote(vwce.id, date(1, 31), BigDecimal(110))
               )
             )
        _ <-
          portfolio.addActivity(
            testUser,
            activity(investmentAccount, ActivityType.Deposit, date(1, 1), amount = Some("10000"))
          )
        _ <- portfolio.addActivity(
               testUser,
               activity(
                 investmentAccount,
                 ActivityType.Buy,
                 date(1, 2),
                 Some(aapl),
                 Some("20"),
                 Some("150"),
                 fee = Some("1")
               )
             )
        _ <- portfolio.addActivity(
               testUser,
               activity(
                 investmentAccount,
                 ActivityType.Buy,
                 date(1, 3),
                 Some(vwce),
                 Some("30"),
                 Some("100")
               )
             )
        _ <- portfolio.addActivity(
               testUser,
               activity(
                 investmentAccount,
                 ActivityType.Sell,
                 date(1, 20),
                 Some(aapl),
                 Some("5"),
                 Some("170")
               )
             )
        _ <-
          portfolio.addActivity(
            testUser,
            activity(
              investmentAccount,
              ActivityType.Dividend,
              date(1, 25),
              Some(aapl),
              amount = Some("12")
            )
          )
        excessPortfolioError <- portfolio
                                  .addActivity(
                                    testUser,
                                    activity(
                                      investmentAccount,
                                      ActivityType.Sell,
                                      date(1, 26),
                                      Some(aapl),
                                      Some("100"),
                                      Some("170")
                                    )
                                  )
                                  .flip
        hold          <- portfolio.holdings(testUser, None, date(1, 31), usd)
        perf          <- portfolio.performance(testUser, None, date(1, 1), date(1, 31), usd)
        incomeSummary <- portfolio.income(testUser, None, date(1, 1), date(1, 31), usd)
        real          <- portfolio.realized(testUser, None, date(1, 1), date(1, 31), usd)
        regions       <- portfolio.allocation(testUser, "region", date(1, 31), usd)
      } yield {
        val aaplRow = hold.positions.find(_.assetId == aapl.id)
        val vwceRow = hold.positions.find(_.assetId == vwce.id)
        assertTrue(
          excessPortfolioError match {
            case PortfolioError.InsufficientQuantity(_, _, _, _) => true
            case _                                               => false
          },
          aaplRow.map(_.quantity).contains(BigDecimal(15)),
          aaplRow.map(_.marketValueBase).contains(BigDecimal("2700.00")),
          vwceRow.map(_.marketValueBase).contains(BigDecimal("3630.00")), // 30 x 110 x 1.10
          vwceRow.map(_.costBase).contains(BigDecimal("3300.00")),
          hold.total == BigDecimal("10891.00"),
          hold.cash == BigDecimal("4561.00"),
          perf.returns.exists(r => r.netFlows == BigDecimal("0.00") && r.twr > 0),
          incomeSummary.dividends == BigDecimal("12.00"),
          real.realizedBase == BigDecimal("99.75"), // 850 - 5/20 of 3,001
          regions.find(_.category == "US").map(_.value).contains(BigDecimal("2178.00"))
        )
      }
    },
    test("income is that of the chosen accounts, each payment at the rate of its own day") {
      val testUser = newUser
      for {
        portfolio     <- portfolio
        firstAccount  <- account(testUser, Title("First"))
        secondAccount <- account(testUser, Title("Second"))
        usdAsset      <- asset(Symbol("INCUSD"), AssetKind.Equity, usd)
        gbpAsset      <- asset(Symbol("INCGBP"), AssetKind.Equity, CurrencyCode.GBP)
        _             <- portfolio.addFxRates(
               List(
                 FxQuote(CurrencyCode.GBP, usd, date(2, 1), BigDecimal("1.20")),
                 FxQuote(CurrencyCode.GBP, usd, date(3, 1), BigDecimal("1.30"))
               )
             )
        _ <- ZIO.foreachDiscard(
               List(
                 activity(firstAccount, ActivityType.Deposit, date(1, 1), amount = Some("5000")),
                 activity(
                   firstAccount,
                   ActivityType.Dividend,
                   date(2, 10),
                   Some(gbpAsset),
                   amount = Some("10")
                 ),
                 activity(
                   firstAccount,
                   ActivityType.Dividend,
                   date(3, 10),
                   Some(gbpAsset),
                   amount = Some("10")
                 ),
                 activity(firstAccount, ActivityType.Interest, date(3, 11), amount = Some("3")),
                 // After the period
                 activity(firstAccount, ActivityType.Interest, date(4, 1), amount = Some("100")),
                 activity(
                   secondAccount,
                   ActivityType.Dividend,
                   date(3, 12),
                   Some(usdAsset),
                   amount = Some("7")
                 )
               )
             )(portfolio.addActivity(testUser, _))
        ofAll   <- portfolio.income(testUser, None, date(1, 1), date(3, 31), usd)
        ofFirst <-
          portfolio.income(testUser, Some(List(firstAccount.id)), date(1, 1), date(3, 31), usd)
      } yield assertTrue(
        ofAll.total == BigDecimal("35.00"), // 12 + 13 + 3 + 7
        ofAll.dividends == BigDecimal("32.00"),
        ofAll.interest == BigDecimal("3.00"),
        ofAll.trailingTwelveMonths == BigDecimal("35.00"),
        ofAll.byAsset == List(
          gbpAsset.id -> BigDecimal("25.00"),
          usdAsset.id -> BigDecimal("7.00")
        ),
        ofFirst.total == BigDecimal("28.00"),
        ofFirst.byAsset == List(gbpAsset.id -> BigDecimal("25.00"))
      )
    },
    test("refused: an edit or delete that would leave a later sale without its shares") {
      val testUser = newUser
      for {
        portfolio         <- portfolio
        investmentAccount <- account(testUser, Title("Edits"))
        msft              <- asset(Symbol("MSFT"), AssetKind.Equity, usd)
        buy               <-
          portfolio.addActivity(
            testUser,
            activity(
              investmentAccount,
              ActivityType.Buy,
              date(2, 1),
              Some(msft),
              Some("10"),
              Some("400")
            )
          )
        _ <- portfolio.addActivity(
               testUser,
               activity(
                 investmentAccount,
                 ActivityType.Sell,
                 date(2, 5),
                 Some(msft),
                 Some("8"),
                 Some("410")
               )
             )
        deletedPortfolioError <- portfolio.deleteActivity(testUser, buy.id).flip
        less                  <-
          portfolio
            .updateActivity(
              testUser,
              buy.id,
              activity(
                investmentAccount,
                ActivityType.Buy,
                date(2, 1),
                Some(msft),
                Some("5"),
                Some("400")
              )
            )
            .flip
        updatedActivity <-
          portfolio.updateActivity(
            testUser,
            buy.id,
            activity(
              investmentAccount,
              ActivityType.Buy,
              date(2, 1),
              Some(msft),
              Some("12"),
              Some("390")
            )
          )
        hold <- portfolio.holdings(testUser, Some(List(investmentAccount.id)), date(2, 28), usd)
      } yield assertTrue(
        List(deletedPortfolioError, less).forall {
          case PortfolioError.InsufficientQuantity(_, _, _, _) => true
          case _                                               => false
        },
        updatedActivity.quantity.contains(BigDecimal(12)),
        hold.positions.map(_.quantity) == List(BigDecimal(4))
      )
    },
    test("CSV import creates unknown assets and is idempotent") {
      val testUser = newUser
      for {
        portfolio             <- portfolio
        investmentAccount     <- account(testUser, Title("Imported"))
        previewActivityReport <-
          portfolio.importCsv(testUser, investmentAccount.id, csv, dryRun = true)
        firstActivityReport <-
          portfolio.importCsv(testUser, investmentAccount.id, csv, dryRun = false)
        secondActivityReport <-
          portfolio.importCsv(testUser, investmentAccount.id, csv, dryRun = false)
        acts <-
          portfolio.activities(testUser, Some(investmentAccount.id), date(1, 1), date(12, 31), 100)
        newest <-
          portfolio.activities(testUser, Some(investmentAccount.id), date(1, 1), date(12, 31), 2)
        badPortfolioError <-
          portfolio
            .importCsv(testUser, investmentAccount.id, "date,type\n2026-01-01,buy", dryRun = false)
            .flip
      } yield assertTrue(
        (
          previewActivityReport.imported,
          previewActivityReport.createdAssets.map(s => s: String)
        ) == (
          3,
          List("NVDA")
        ),
        firstActivityReport.imported == 3,
        (secondActivityReport.imported, secondActivityReport.duplicates) == (0, 3),
        acts.size == 3,
        newest.map(_.id.value.toString) == acts.take(2).map(_.id.value.toString),
        acts.map(_.date.toString) == acts.map(_.date.toString).sorted.reverse,
        badPortfolioError match {
          case PortfolioError.ImportFailed(_) => true
          case _                              => false
        }
      )
    },
    test("refused: the same CSV imported by requests at the same moment is kept once") {
      val testUser = newUser
      for {
        portfolio         <- portfolio
        investmentAccount <- account(testUser, Title("Raced import"))
        reports           <- ZIO.foreachPar(1 to 4)(_ =>
                     portfolio.importCsv(testUser, investmentAccount.id, csv, dryRun = false).either
                   )
        acts <-
          portfolio.activities(testUser, Some(investmentAccount.id), date(1, 1), date(12, 31), 100)
      } yield assertTrue(acts.size == 3, reports.collect { case Right(r) => r.imported }.sum == 3)
    },
    test("refused: another owner's account, in a write, a read and a toggle") {
      val (testUser, you) = (newUser, newUser)
      for {
        portfolio               <- portfolio
        ownInvestmentAccount    <- account(testUser, Title("Private"))
        theirInvestmentAccounts <- portfolio.accounts(you)
        write                   <-
          portfolio
            .addActivity(
              you,
              activity(ownInvestmentAccount, ActivityType.Deposit, date(7, 1), amount = Some("1"))
            )
            .flip
        read                     <- portfolio.holdings(you, Some(List(ownInvestmentAccount.id)), date(7, 1), usd).flip
        changedInvestmentAccount <-
          portfolio.setAccountActive(you, ownInvestmentAccount.id, active = false)
      } yield assertTrue(
        theirInvestmentAccounts.isEmpty,
        write == PortfolioError.AccountNotFound(ownInvestmentAccount.id),
        read == PortfolioError.AccountNotFound(ownInvestmentAccount.id),
        changedInvestmentAccount.isEmpty
      )
    },
    test("recorded loan payments lower the balance by their principal; another user can't add or delete them") {
      val (testUser, you)                   = (newUser, newUser)
      def pay(date: LocalDate, amount: Int) =
        NewLoanPayment(date, BigDecimal(amount), None, None, None)
      for {
        netWorth <- ZIO.serviceWith[PortfolioServices](_.netWorth)
        loan     <- netWorth.createLiability(
                  testUser,
                  NewLiability(
                    LiabilityKind.Personal,
                    Title("Loan"),
                    usd,
                    BigDecimal(12_000),
                    BigDecimal("0.12"),
                    12,
                    date(1, 1),
                    None,
                    None,
                    Some(Repayment.FixedPrincipal)
                  )
                )
        loanSchedule            <- netWorth.schedule(testUser, loan.id)
        otherUserPortfolioError <- netWorth.addPayment(you, loan.id, pay(date(2, 1), 1_000)).flip
        tooMuch                 <- netWorth.addPayment(testUser, loan.id, pay(date(2, 1), 13_000)).either
        paidLoanPayment         <- netWorth.addPayment(testUser, loan.id, pay(date(2, 1), 1_000))
        worth                   <- netWorth.netWorthOn(testUser, date(6, 1), usd)
        refusedPortfolioError   <- netWorth.deletePayment(you, loan.id, paidLoanPayment.id).flip
        loanPayments            <- netWorth.payments(testUser, loan.id)
        _                       <- netWorth.deletePayment(testUser, loan.id, paidLoanPayment.id)
        noLoanPayments          <- netWorth.payments(testUser, loan.id)
      } yield assertTrue(
        loanSchedule.rows.map(_.principal).distinct == List(BigDecimal(1_000)),
        otherUserPortfolioError == PortfolioError.LiabilityNotFound(loan.id),
        tooMuch.isLeft,
        (paidLoanPayment.principal, paidLoanPayment.interest) == (BigDecimal(880), BigDecimal(120)),
        worth.liabilities.map(_.value) == List(BigDecimal(11_120)),
        refusedPortfolioError == PortfolioError.LoanPaymentNotFound(paidLoanPayment.id),
        loanPayments.map(_.id) == List(paidLoanPayment.id),
        noLoanPayments.isEmpty
      )
    },
    test("a watchlist is its owner's, holds an asset once, and shows the latest price") {
      val (testUser, you) = (newUser, newUser)
      val unknown         = AssetId.assume(UUID.randomUUID())
      for {
        portfolio <- portfolio
        asset     <- asset(Symbol("WATCHD"), AssetKind.Equity, usd)
        _         <- portfolio.addSharedQuotes(
               List(
                 Quote(asset.id, date(1, 2), BigDecimal(100)),
                 Quote(asset.id, date(1, 5), BigDecimal(110))
               )
             )
        missingPortfolioError  <- portfolio.watch(testUser, unknown).flip
        _                      <- ZIO.foreachParDiscard(1 to 4)(_ => portfolio.watch(testUser, asset.id))
        seenWatchedAssets      <- portfolio.watchlist(testUser, date(1, 6))
        theirWatchedAssets     <- portfolio.watchlist(you, date(1, 6))
        refused                <- portfolio.unwatch(you, asset.id).either
        _                      <- portfolio.unwatch(testUser, asset.id)
        remainingWatchedAssets <- portfolio.watchlist(testUser, date(1, 6))
      } yield assertTrue(
        missingPortfolioError == PortfolioError.AssetNotFound(unknown),
        seenWatchedAssets.map(w => (w.asset.id, w.price, w.changePct)) == List(
          (asset.id, Some(BigDecimal(110)), Some(BigDecimal(10)))
        ),
        theirWatchedAssets.isEmpty,
        refused.isLeft,
        remainingWatchedAssets.isEmpty
      )
    },
    test("net worth can leave out kinds of assets") {
      val testUser = newUser
      for {
        netWorth <- ZIO.serviceWith[PortfolioServices](_.netWorth)
        _        <- netWorth.createAltAsset(
               testUser,
               NewAltAsset(
                 AltAssetKind.RealEstate,
                 Title("Flat"),
                 usd,
                 BigDecimal(1_000),
                 date(1, 1),
                 None,
                 None,
                 None,
                 None,
                 None
               )
             )
        totalNetWorth           <- netWorth.netWorthOn(testUser, date(2, 1), usd)
        netWorthWithoutProperty <-
          netWorth.netWorthOn(
            testUser,
            date(2, 1),
            usd,
            NetWorthExclusions(Set(AltAssetKind.RealEstate), ventures = false)
          )
      } yield assertTrue(
        totalNetWorth.totalAssets == BigDecimal(1_000),
        netWorthWithoutProperty.totalAssets == BigDecimal(0)
      )
    }
  ).provideLayer(TestServices.portfolio) @@ TestAspect.timeout(3.minutes)

}
