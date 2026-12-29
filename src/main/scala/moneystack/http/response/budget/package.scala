package moneystack.http.response.budget

import java.time.LocalDate

import zio.json.*

import moneystack.model.budget.*
import moneystack.model.budget.RuleJson.given
import moneystack.model.budget.SplitJson.given
import moneystack.model.Period
import io.github.iltotore.iron.zioJson.given

given JsonEncoder[BudgetAccount]           = DeriveJsonEncoder.gen[BudgetAccount]
given JsonEncoder[BudgetAccountView]       = DeriveJsonEncoder.gen[BudgetAccountView]
given JsonEncoder[BudgetAccountInvitation] = DeriveJsonEncoder.gen[BudgetAccountInvitation]
given JsonEncoder[Category]                = DeriveJsonEncoder.gen[Category]
given JsonEncoder[Payee]                   = DeriveJsonEncoder.gen[Payee]
given JsonEncoder[Tag]                     = DeriveJsonEncoder.gen[Tag]
given JsonEncoder[Transaction]             = DeriveJsonEncoder.gen[Transaction]
given JsonEncoder[Rule]                    = DeriveJsonEncoder.gen[Rule]
given JsonEncoder[RuleRun]                 = DeriveJsonEncoder.gen[RuleRun]

given JsonEncoder[TransactionImportReport] =
  DeriveJsonEncoder.gen[TransactionImportReport]

given JsonEncoder[DefaultTags]        = DeriveJsonEncoder.gen[DefaultTags]
given JsonEncoder[TransferMatch]      = DeriveJsonEncoder.gen[TransferMatch]
given JsonEncoder[ReviewItem]         = DeriveJsonEncoder.gen[ReviewItem]
given JsonEncoder[Review]             = DeriveJsonEncoder.gen[Review]
given JsonEncoder[RejectedTransfer]   = DeriveJsonEncoder.gen[RejectedTransfer]
given JsonEncoder[LinkedTransfers]    = DeriveJsonEncoder.gen[LinkedTransfers]
given JsonEncoder[BulkTransfer]       = DeriveJsonEncoder.gen[BulkTransfer]
given JsonEncoder[ImportRecord]       = DeriveJsonEncoder.gen[ImportRecord]
given JsonEncoder[TrashedTransaction] = DeriveJsonEncoder.gen[TrashedTransaction]
given JsonEncoder[CategoryLimit]      = DeriveJsonEncoder.gen[CategoryLimit]
given JsonEncoder[Budget]             = DeriveJsonEncoder.gen[Budget]
given JsonEncoder[Period]             = DeriveJsonEncoder.gen[Period]
given JsonEncoder[LimitStatus]        = DeriveJsonEncoder.gen[LimitStatus]
given JsonEncoder[Pace]               = DeriveJsonEncoder.gen[Pace]
given JsonEncoder[BudgetStatus]       = DeriveJsonEncoder.gen[BudgetStatus]
given JsonEncoder[BudgetPeriodMark]   = DeriveJsonEncoder.gen[BudgetPeriodMark]
given JsonEncoder[TagTotal]           = DeriveJsonEncoder.gen[TagTotal]
given JsonEncoder[BudgetView]         = DeriveJsonEncoder.gen[BudgetView]
given JsonEncoder[PeriodSpend]        = DeriveJsonEncoder.gen[PeriodSpend]

given JsonEncoder[PeriodTransactions] =
  DeriveJsonEncoder.gen[PeriodTransactions]

given JsonEncoder[ScheduledBill]        = DeriveJsonEncoder.gen[ScheduledBill]
given JsonEncoder[BudgetAverages]       = DeriveJsonEncoder.gen[BudgetAverages]
given JsonEncoder[RecurringTransaction] = DeriveJsonEncoder.gen[RecurringTransaction]

given JsonEncoder[RecurringTransactionView] =
  DeriveJsonEncoder.gen[RecurringTransactionView]

given JsonEncoder[UpcomingTransaction] =
  DeriveJsonEncoder.gen[UpcomingTransaction]

given JsonEncoder[SubscriptionCost] =
  DeriveJsonEncoder.gen[SubscriptionCost]

given JsonEncoder[CalendarPayment] = DeriveJsonEncoder.gen[CalendarPayment]

given JsonEncoder[RecurringTransactionSuggestion] =
  DeriveJsonEncoder.gen[RecurringTransactionSuggestion]

given JsonEncoder[RejectedRecurringTransaction] =
  DeriveJsonEncoder.gen[RejectedRecurringTransaction]

given JsonEncoder[CalendarLoanPayment]  = DeriveJsonEncoder.gen[CalendarLoanPayment]
given JsonEncoder[CalendarDay]          = DeriveJsonEncoder.gen[CalendarDay]
given JsonEncoder[LowBalance]           = DeriveJsonEncoder.gen[LowBalance]
given JsonEncoder[BudgetCalendar]       = DeriveJsonEncoder.gen[BudgetCalendar]
given JsonEncoder[Objective]            = DeriveJsonEncoder.gen[Objective]
given JsonEncoder[ObjectiveProgress]    = DeriveJsonEncoder.gen[ObjectiveProgress]
given JsonEncoder[Summary]              = DeriveJsonEncoder.gen[Summary]
given JsonEncoder[CategoryTotal]        = DeriveJsonEncoder.gen[CategoryTotal]
given JsonEncoder[TrendPoint]           = DeriveJsonEncoder.gen[TrendPoint]
given JsonEncoder[CategoryChange]       = DeriveJsonEncoder.gen[CategoryChange]
given JsonEncoder[FlowLink]             = DeriveJsonEncoder.gen[FlowLink]
given JsonEncoder[BudgetAccountBalance] = DeriveJsonEncoder.gen[BudgetAccountBalance]
given JsonEncoder[Balances]             = DeriveJsonEncoder.gen[Balances]
given JsonEncoder[Streak]               = DeriveJsonEncoder.gen[Streak]
given JsonEncoder[Recap]                = DeriveJsonEncoder.gen[Recap]

private final case class DayBalance(date: LocalDate, balanceMinor: Long) derives JsonEncoder
given JsonEncoder[(LocalDate, Long)]    = JsonEncoder[DayBalance].contramap(DayBalance(_, _))
given JsonEncoder[MergeReport]          = DeriveJsonEncoder.gen[MergeReport]
given JsonEncoder[TransactionTemplate]  = DeriveJsonEncoder.gen[TransactionTemplate]
given JsonEncoder[PivotColumn]          = DeriveJsonEncoder.gen[PivotColumn]
given JsonEncoder[PivotLine]            = DeriveJsonEncoder.gen[PivotLine]
given JsonEncoder[PivotTable]           = DeriveJsonEncoder.gen[PivotTable]
given JsonEncoder[Attachment]           = DeriveJsonEncoder.gen[Attachment]
given JsonEncoder[BankConnection]       = DeriveJsonEncoder.gen[BankConnection]
given JsonEncoder[ConnectedBankAccount] = DeriveJsonEncoder.gen[ConnectedBankAccount]
given JsonEncoder[BankConnectionView]   = DeriveJsonEncoder.gen[BankConnectionView]
