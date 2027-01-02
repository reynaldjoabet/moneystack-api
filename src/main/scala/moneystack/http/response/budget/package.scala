package moneystack.http.response.budget

import java.time.LocalDate

import moneystack.http.response.ResponseEncoder
import moneystack.http.response.ResponseEncoder.keyed
import moneystack.model.budget.*
import moneystack.model.Period
import io.github.iltotore.iron.jsoniter.given

private given ResponseEncoder[RuleCondition] =
  ResponseEncoder
    .derived[RuleJson.ConditionFields[java.util.UUID]]
    .contramap(RuleJson.conditionFields)

private given ResponseEncoder[Action] =
  ResponseEncoder.derived[RuleJson.ActionFields].contramap(RuleJson.actionFields)

given ResponseEncoder[BudgetAccount]           = ResponseEncoder.derived[BudgetAccount]
given ResponseEncoder[BudgetAccountView]       = ResponseEncoder.derived[BudgetAccountView]
given ResponseEncoder[BudgetAccountInvitation] = ResponseEncoder.derived[BudgetAccountInvitation]

given ResponseEncoder[Category] =
  ResponseEncoder.derived[CategoryResponse].contramap(CategoryResponse.from)

given ResponseEncoder[Payee] = ResponseEncoder.derived[PayeeResponse].contramap(PayeeResponse.from)
given ResponseEncoder[Tag]   = ResponseEncoder.derived[TagResponse].contramap(TagResponse.from)

given ResponseEncoder[Transaction] =
  ResponseEncoder.derived[TransactionResponse].contramap(TransactionResponse.from)

given ResponseEncoder[Rule]          = ResponseEncoder.derived[RuleResponse].contramap(RuleResponse.from)
given ResponseEncoder[RuleRunReport] = ResponseEncoder.derived[RuleRunReport]

given ResponseEncoder[TransactionImportReport] =
  ResponseEncoder.derived[TransactionImportReport]

given ResponseEncoder[DefaultTags]           = ResponseEncoder.derived[DefaultTags]
given ResponseEncoder[TransferMatch]         = ResponseEncoder.derived[TransferMatch]
given ResponseEncoder[TransactionReviewItem] = ResponseEncoder.derived[TransactionReviewItem]

given ResponseEncoder[TransactionReview] =
  ResponseEncoder.derived[TransactionReview]

given ResponseEncoder[RejectedTransfer]   = ResponseEncoder.derived[RejectedTransfer]
given ResponseEncoder[LinkedTransfers]    = ResponseEncoder.derived[LinkedTransfers]
given ResponseEncoder[BulkTransfer]       = ResponseEncoder.derived[BulkTransfer]
given ResponseEncoder[ImportRecord]       = ResponseEncoder.derived[ImportRecord]
given ResponseEncoder[TrashedTransaction] = ResponseEncoder.derived[TrashedTransaction]
given ResponseEncoder[CategoryLimit]      = ResponseEncoder.derived[CategoryLimit]

given ResponseEncoder[Budget] =
  ResponseEncoder.derived[BudgetResponse].contramap(BudgetResponse.from)

given ResponseEncoder[Period]           = ResponseEncoder.derived[Period]
given ResponseEncoder[LimitStatus]      = ResponseEncoder.derived[LimitStatus]
given ResponseEncoder[Pace]             = ResponseEncoder.derived[Pace]
given ResponseEncoder[BudgetStatus]     = ResponseEncoder.derived[BudgetStatus]
given ResponseEncoder[BudgetPeriodMark] = ResponseEncoder.derived[BudgetPeriodMark]
given ResponseEncoder[TagTotal]         = ResponseEncoder.derived[TagTotal]
given ResponseEncoder[BudgetView]       = ResponseEncoder.derived[BudgetView]
given ResponseEncoder[PeriodSpend]      = ResponseEncoder.derived[PeriodSpend]

given ResponseEncoder[PeriodTransactions] =
  ResponseEncoder.derived[PeriodTransactions]

given ResponseEncoder[ScheduledBill]  = ResponseEncoder.derived[ScheduledBill]
given ResponseEncoder[BudgetAverages] = ResponseEncoder.derived[BudgetAverages]

given ResponseEncoder[RecurringTransaction] =
  ResponseEncoder.derived[RecurringTransactionResponse].contramap(RecurringTransactionResponse.from)

given ResponseEncoder[RecurringTransactionView] =
  ResponseEncoder.derived[RecurringTransactionView]

given ResponseEncoder[UpcomingTransaction] =
  ResponseEncoder.derived[UpcomingTransaction]

given ResponseEncoder[SubscriptionCost] =
  ResponseEncoder.derived[SubscriptionCost]

given ResponseEncoder[CalendarPayment] = ResponseEncoder.derived[CalendarPayment]

given ResponseEncoder[RecurringTransactionSuggestion] =
  ResponseEncoder.derived[RecurringTransactionSuggestion]

given ResponseEncoder[RejectedRecurringTransaction] =
  ResponseEncoder
    .derived[RejectedRecurringTransactionResponse]
    .contramap(RejectedRecurringTransactionResponse.from)

given ResponseEncoder[CalendarLoanPayment] = ResponseEncoder.derived[CalendarLoanPayment]
given ResponseEncoder[CalendarDay]         = ResponseEncoder.derived[CalendarDay]
given ResponseEncoder[LowBalance]          = ResponseEncoder.derived[LowBalance]
given ResponseEncoder[BudgetCalendar]      = ResponseEncoder.derived[BudgetCalendar]

given ResponseEncoder[Objective] =
  ResponseEncoder.derived[ObjectiveResponse].contramap(ObjectiveResponse.from)

given ResponseEncoder[ObjectiveProgress]    = ResponseEncoder.derived[ObjectiveProgress]
given ResponseEncoder[Summary]              = ResponseEncoder.derived[Summary]
given ResponseEncoder[CategoryTotal]        = ResponseEncoder.make[CategoryTotal](recursive = true)
given ResponseEncoder[TrendPoint]           = ResponseEncoder.derived[TrendPoint]
given ResponseEncoder[CategoryChange]       = ResponseEncoder.derived[CategoryChange]
given ResponseEncoder[FlowLink]             = ResponseEncoder.derived[FlowLink]
given ResponseEncoder[BudgetAccountBalance] = ResponseEncoder.derived[BudgetAccountBalance]

given ResponseEncoder[BudgetAccountBalances] =
  ResponseEncoder.derived[BudgetAccountBalances]

given ResponseEncoder[Streak] = ResponseEncoder.derived[Streak]
given ResponseEncoder[Recap]  = ResponseEncoder.derived[Recap]

private final case class DayBalance(date: LocalDate, balanceMinor: Long) derives ResponseEncoder
given ResponseEncoder[(LocalDate, Long)] = ResponseEncoder[DayBalance].contramap(DayBalance(_, _))
given ResponseEncoder[MergeReport]       = ResponseEncoder.derived[MergeReport]

given ResponseEncoder[TransactionTemplate] =
  ResponseEncoder.derived[TransactionTemplateResponse].contramap(TransactionTemplateResponse.from)

given ResponseEncoder[PivotColumn]          = ResponseEncoder.derived[PivotColumn]
given ResponseEncoder[PivotLine]            = ResponseEncoder.derived[PivotLine]
given ResponseEncoder[PivotTable]           = ResponseEncoder.derived[PivotTable]
given ResponseEncoder[Attachment]           = ResponseEncoder.derived[Attachment]
given ResponseEncoder[BankConnection]       = ResponseEncoder.derived[BankConnection]
given ResponseEncoder[ConnectedBankAccount] = ResponseEncoder.derived[ConnectedBankAccount]
given ResponseEncoder[BankConnectionView]   = ResponseEncoder.derived[BankConnectionView]

given dateMap: ResponseEncoder[Map[String, Option[LocalDate]]] =
  ResponseEncoder.derived[Map[String, Option[LocalDate]]]
