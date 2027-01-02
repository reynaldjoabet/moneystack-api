package moneystack.http.response

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import moneystack.http.request.accounting.SaveDocumentRequest
import moneystack.model.{Period, UserDeletion}

/**
  * Answers are written directly from the types of the model. So a field that gets a new name there
  * gets it in the JSON too, and a new field is sent to callers by itself. Here both are noticed.
  */
class ResponseFieldsSuite extends munit.FunSuite {

  private val accepted = Path.of("src/test/resources/response-fields.txt")
  private val current  = Path.of("target/response-fields.txt")

  private def all: List[ResponseFields] =
    accounting ++ budget ++ notification ++ portfolio ++ userdata

  test("the fields of every answer are the accepted ones") {
    val lines = ResponseFields.describe(all)
    Files.write(current, lines.asJava)
    assertEquals(
      lines.mkString("\n"),
      Files.readAllLines(accepted).asScala.mkString("\n"),
      s"The JSON of an answer has changed, which can break apps. If that is meant, and nobody gets to see what they shouldn't: cp $current $accepted"
    )
  }

  test("every type that is written as an object is checked") {
    val Encoder =
      """(?m)^given (?:\w+: )?ResponseEncoder\[(\w+)\]\s*=(?!\s*ResponseEncoder\.string)""".r
    val files   = Files.walk(Path.of("src/main/scala/moneystack/http/response"))
    val encoded =
      try
        files
          .iterator()
          .asScala
          .filter(_.endsWith("package.scala"))
          .flatMap(file => Encoder.findAllMatchIn(Files.readString(file)).map(_.group(1).nn))
          .toSet
      finally files.close()
    assert(encoded.size > 100)
    assertEquals(encoded.diff(all.map(_.typeName).toSet), Set.empty[String])
  }

  private def accounting: List[ResponseFields] = {
    import moneystack.http.response.accounting.{given, *}
    import moneystack.model.accounting.*
    List(
      ResponseFields.of[Aging],
      ResponseFields.of[AgingBuckets],
      ResponseFields.of[AgingDocument],
      ResponseFields.of[Allocation],
      ResponseFields.of[BalanceSheet],
      ResponseFields.of[BankRule],
      ResponseFields.of[BankRuleCondition],
      ResponseFields.of[BankTransaction],
      ResponseFields.of[BankTransactionImportReport],
      ResponseFields.of[Contact],
      ResponseFields.of[ContactAging],
      ResponseFields.of[Document],
      ResponseFields.of[DocumentDetails],
      ResponseFields.of[DocumentEvent],
      ResponseFields.of[DocumentLine],
      ResponseFields.of[DocumentSummary],
      ResponseFields.of[Draft],
      ResponseFields.of[DraftResponse],
      ResponseFields.of[FxRate],
      ResponseFields.of[GeneralLedger],
      ResponseFields.of[GeneralLedgerAccount],
      ResponseFields.of[GeneralLedgerLine],
      ResponseFields.of[InventoryAdjustment],
      ResponseFields.of[InventoryValuation],
      ResponseFields.of[Item],
      ResponseFields.of[ItemValuation],
      ResponseFields.of[JournalEntry],
      ResponseFields.of[JournalHeader],
      ResponseFields.of[LedgerAccount],
      ResponseFields.of[LedgerLock],
      ResponseFields.of[PostedJournalLine],
      ResponseFields.of[ProfitAndLoss],
      ResponseFields.of[Reconciliation],
      ResponseFields.of[ReconciliationLine],
      ResponseFields.of[ReconciliationView],
      ResponseFields.of[RecurringDocument],
      ResponseFields.of[RecurringDocumentResponse],
      ResponseFields.of[RecurringDocumentRunReport],
      ResponseFields.of[ReportLine],
      ResponseFields.of[ReportSection],
      ResponseFields.of[SalesTax],
      ResponseFields.of[SalesTaxLine],
      ResponseFields.of[SaveDocumentRequest],
      ResponseFields.of[Settlement],
      ResponseFields.of[SettlementDetails],
      ResponseFields.of[TaxRate],
      ResponseFields.of[TrialBalance],
      ResponseFields.of[TrialBalanceLine]
    )
  }

  private def budget: List[ResponseFields] = {
    import moneystack.http.response.budget.given
    import moneystack.model.budget.*
    List(
      ResponseFields.of[Attachment],
      ResponseFields.of[BankConnection],
      ResponseFields.of[BankConnectionView],
      ResponseFields.of[Budget],
      ResponseFields.of[BudgetAccount],
      ResponseFields.of[BudgetAccountBalance],
      ResponseFields.of[BudgetAccountBalances],
      ResponseFields.of[BudgetAccountInvitation],
      ResponseFields.of[BudgetAccountView],
      ResponseFields.of[BudgetAverages],
      ResponseFields.of[BudgetCalendar],
      ResponseFields.of[BudgetPeriodMark],
      ResponseFields.of[BudgetStatus],
      ResponseFields.of[BudgetView],
      ResponseFields.of[BulkTransfer],
      ResponseFields.of[CalendarDay],
      ResponseFields.of[CalendarLoanPayment],
      ResponseFields.of[CalendarPayment],
      ResponseFields.of[Category],
      ResponseFields.of[CategoryChange],
      ResponseFields.of[CategoryLimit],
      ResponseFields.of[CategoryTotal],
      ResponseFields.of[ConnectedBankAccount],
      ResponseFields.of[DefaultTags],
      ResponseFields.of[FlowLink],
      ResponseFields.of[ImportRecord],
      ResponseFields.of[LimitStatus],
      ResponseFields.of[LinkedTransfers],
      ResponseFields.of[LowBalance],
      ResponseFields.of[MergeReport],
      ResponseFields.of[Objective],
      ResponseFields.of[ObjectiveProgress],
      ResponseFields.of[Pace],
      ResponseFields.of[Payee],
      ResponseFields.of[Period],
      ResponseFields.of[PeriodSpend],
      ResponseFields.of[PeriodTransactions],
      ResponseFields.of[PivotColumn],
      ResponseFields.of[PivotLine],
      ResponseFields.of[PivotTable],
      ResponseFields.of[Recap],
      ResponseFields.of[RecurringTransaction],
      ResponseFields.of[RecurringTransactionSuggestion],
      ResponseFields.of[RecurringTransactionView],
      ResponseFields.of[RejectedRecurringTransaction],
      ResponseFields.of[RejectedTransfer],
      ResponseFields.of[Rule],
      ResponseFields.of[RuleRunReport],
      ResponseFields.of[ScheduledBill],
      ResponseFields.of[Streak],
      ResponseFields.of[SubscriptionCost],
      ResponseFields.of[Summary],
      ResponseFields.of[Tag],
      ResponseFields.of[TagTotal],
      ResponseFields.of[Transaction],
      ResponseFields.of[TransactionImportReport],
      ResponseFields.of[TransactionReview],
      ResponseFields.of[TransactionReviewItem],
      ResponseFields.of[TransactionTemplate],
      ResponseFields.of[TransferMatch],
      ResponseFields.of[TrashedTransaction],
      ResponseFields.of[TrendPoint],
      ResponseFields.of[UpcomingTransaction]
    )
  }

  private def notification: List[ResponseFields] = {
    import moneystack.http.response.notification.{given, *}
    import moneystack.model.notification.*
    List(
      ResponseFields.of[EmailAddress],
      ResponseFields.of[Notification],
      ResponseFields.of[NotificationPreference],
      ResponseFields.of[PushDevice],
      ResponseFields.of[PushKeyResponse]
    )
  }

  private def portfolio: List[ResponseFields] = {
    import moneystack.http.response.portfolio.given
    import moneystack.model.portfolio.*
    List(
      ResponseFields.of[Activity],
      ResponseFields.of[ActivityImportReport],
      ResponseFields.of[AllocationTarget],
      ResponseFields.of[AltAsset],
      ResponseFields.of[AltValuation],
      ResponseFields.of[Asset],
      ResponseFields.of[BalanceSnapshot],
      ResponseFields.of[CategoryDrift],
      ResponseFields.of[Classification],
      ResponseFields.of[ContributionLimit],
      ResponseFields.of[DailyValue],
      ResponseFields.of[Disposal],
      ResponseFields.of[FirePercentiles],
      ResponseFields.of[FireResult],
      ResponseFields.of[FireYear],
      ResponseFields.of[Goal],
      ResponseFields.of[GoalFunding],
      ResponseFields.of[GoalProgress],
      ResponseFields.of[HoldingView],
      ResponseFields.of[Holdings],
      ResponseFields.of[IncomeSummary],
      ResponseFields.of[InvestmentAccount],
      ResponseFields.of[Liability],
      ResponseFields.of[LiabilityStatement],
      ResponseFields.of[LimitProgress],
      ResponseFields.of[LoanInstallment],
      ResponseFields.of[LoanPayment],
      ResponseFields.of[LoanSchedule],
      ResponseFields.of[NetWorth],
      ResponseFields.of[NetWorthLine],
      ResponseFields.of[NetWorthPoint],
      ResponseFields.of[PerformanceReport],
      ResponseFields.of[PriceAlert],
      ResponseFields.of[PriceSource],
      ResponseFields.of[Quote],
      ResponseFields.of[RealizedGains],
      ResponseFields.of[RebalanceTrade],
      ResponseFields.of[ReturnPoint],
      ResponseFields.of[Returns],
      ResponseFields.of[SaveUpOverview],
      ResponseFields.of[SaveUpPoint],
      ResponseFields.of[Slice],
      ResponseFields.of[UpcomingLoanPayment],
      ResponseFields.of[VentureDeal],
      ResponseFields.of[VentureDetails],
      ResponseFields.of[VentureEvent],
      ResponseFields.of[VentureEventOutcome],
      ResponseFields.of[VentureMetrics],
      ResponseFields.of[VentureOverview],
      ResponseFields.of[VenturePlatform],
      ResponseFields.of[WatchedAsset]
    )
  }

  private def userdata: List[ResponseFields] = {
    import moneystack.http.response.userdata.{given, *}
    import moneystack.model.budget.*
    List(
      ResponseFields.of[SharedAccountsResponse],
      ResponseFields.of[SharedBudgetAccount],
      ResponseFields.of[UserDeletion]
    )
  }

}
