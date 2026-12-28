package moneystack.http.budget

import java.time.LocalDate

import zio.json.*

import moneystack.model.{Frequency, Period}
import moneystack.model.budget.*
import moneystack.model.text.Title
import moneystack.model.EnumCodec
import resourceserver.model.jose.Subject
import io.github.iltotore.iron.zioJson.given
export RuleJson.given
export SplitJson.given

given JsonCodec[BudgetAccountKind] = EnumCodec(BudgetAccountKind.render, BudgetAccountKind.parse)
given JsonCodec[CategoryKind]      = EnumCodec(CategoryKind.render, CategoryKind.parse)
given JsonCodec[CategorySource]    = EnumCodec(CategorySource.render, CategorySource.parse)
given JsonCodec[Recurrence]        = EnumCodec(Recurrence.render, Recurrence.parse)

given JsonCodec[RecurringTransactionKind] =
  EnumCodec(RecurringTransactionKind.render, RecurringTransactionKind.parse)

given JsonCodec[Frequency]     = EnumCodec(Frequency.render, Frequency.parse)
given JsonCodec[ObjectiveKind] = EnumCodec(ObjectiveKind.render, ObjectiveKind.parse)
given JsonCodec[Bucket]        = EnumCodec(Bucket.render, Bucket.parse)

given JsonEncoder[BudgetAccount]              = DeriveJsonEncoder.gen[BudgetAccount]
given JsonEncoder[MoneyApi.BudgetAccountView] = DeriveJsonEncoder.gen[MoneyApi.BudgetAccountView]
given JsonEncoder[BudgetAccountInvitation]    = DeriveJsonEncoder.gen[BudgetAccountInvitation]
given JsonEncoder[Category]                   = DeriveJsonEncoder.gen[Category]
given JsonEncoder[Payee]                      = DeriveJsonEncoder.gen[Payee]
given JsonEncoder[Tag]                        = DeriveJsonEncoder.gen[Tag]
given JsonEncoder[Transaction]                = DeriveJsonEncoder.gen[Transaction]
given JsonEncoder[Rule]                       = DeriveJsonEncoder.gen[Rule]
given JsonEncoder[MoneyApi.RuleRun]           = DeriveJsonEncoder.gen[MoneyApi.RuleRun]

given JsonEncoder[MoneyApi.TransactionImportReport] =
  DeriveJsonEncoder.gen[MoneyApi.TransactionImportReport]

given JsonEncoder[MoneyApi.DefaultTags]      = DeriveJsonEncoder.gen[MoneyApi.DefaultTags]
given JsonEncoder[TransferMatch]             = DeriveJsonEncoder.gen[TransferMatch]
given JsonEncoder[MoneyApi.ReviewItem]       = DeriveJsonEncoder.gen[MoneyApi.ReviewItem]
given JsonEncoder[MoneyApi.Review]           = DeriveJsonEncoder.gen[MoneyApi.Review]
given JsonCodec[MoneyApi.TransferPair]       = DeriveJsonCodec.gen[MoneyApi.TransferPair]
given JsonEncoder[MoneyApi.RejectedTransfer] = DeriveJsonEncoder.gen[MoneyApi.RejectedTransfer]
given JsonEncoder[MoneyApi.LinkedTransfers]  = DeriveJsonEncoder.gen[MoneyApi.LinkedTransfers]
given JsonEncoder[MoneyApi.BulkTransfer]     = DeriveJsonEncoder.gen[MoneyApi.BulkTransfer]
given JsonEncoder[ImportRecord]              = DeriveJsonEncoder.gen[ImportRecord]
given JsonEncoder[TrashedTransaction]        = DeriveJsonEncoder.gen[TrashedTransaction]

given JsonCodec[CategoryLimit]               = DeriveJsonCodec.gen[CategoryLimit]
given JsonEncoder[Budget]                    = DeriveJsonEncoder.gen[Budget]
given JsonEncoder[Period]                    = DeriveJsonEncoder.gen[Period]
given JsonEncoder[LimitStatus]               = DeriveJsonEncoder.gen[LimitStatus]
given JsonEncoder[Pace]                      = DeriveJsonEncoder.gen[Pace]
given JsonEncoder[BudgetStatus]              = DeriveJsonEncoder.gen[BudgetStatus]
given JsonEncoder[BudgetPeriodMark]          = DeriveJsonEncoder.gen[BudgetPeriodMark]
given JsonEncoder[TagTotal]                  = DeriveJsonEncoder.gen[TagTotal]
given JsonEncoder[BudgetPlanApi.BudgetView]  = DeriveJsonEncoder.gen[BudgetPlanApi.BudgetView]
given JsonEncoder[BudgetPlanApi.PeriodSpend] = DeriveJsonEncoder.gen[BudgetPlanApi.PeriodSpend]

given JsonEncoder[BudgetPlanApi.PeriodTransactions] =
  DeriveJsonEncoder.gen[BudgetPlanApi.PeriodTransactions]

given JsonEncoder[ScheduledBill]        = DeriveJsonEncoder.gen[ScheduledBill]
given JsonEncoder[BudgetAverages]       = DeriveJsonEncoder.gen[BudgetAverages]
given JsonEncoder[RecurringTransaction] = DeriveJsonEncoder.gen[RecurringTransaction]

given JsonEncoder[BudgetPlanApi.RecurringTransactionView] =
  DeriveJsonEncoder.gen[BudgetPlanApi.RecurringTransactionView]

given JsonEncoder[BudgetPlanApi.UpcomingTransaction] =
  DeriveJsonEncoder.gen[BudgetPlanApi.UpcomingTransaction]

given JsonEncoder[BudgetPlanApi.SubscriptionCost] =
  DeriveJsonEncoder.gen[BudgetPlanApi.SubscriptionCost]

given JsonEncoder[CalendarPayment] = DeriveJsonEncoder.gen[CalendarPayment]

given JsonEncoder[RecurringTransactionSuggestion] =
  DeriveJsonEncoder.gen[RecurringTransactionSuggestion]

given JsonEncoder[RejectedRecurringTransaction] =
  DeriveJsonEncoder.gen[RejectedRecurringTransaction]

given JsonEncoder[CalendarLoanPayment] = DeriveJsonEncoder.gen[CalendarLoanPayment]
given JsonEncoder[CalendarDay]         = DeriveJsonEncoder.gen[CalendarDay]
given JsonEncoder[LowBalance]          = DeriveJsonEncoder.gen[LowBalance]
given JsonEncoder[BudgetCalendar]      = DeriveJsonEncoder.gen[BudgetCalendar]
given JsonEncoder[Objective]           = DeriveJsonEncoder.gen[Objective]
given JsonEncoder[ObjectiveProgress]   = DeriveJsonEncoder.gen[ObjectiveProgress]

given JsonEncoder[Summary]              = DeriveJsonEncoder.gen[Summary]
given JsonEncoder[CategoryTotal]        = DeriveJsonEncoder.gen[CategoryTotal]
given JsonEncoder[TrendPoint]           = DeriveJsonEncoder.gen[TrendPoint]
given JsonEncoder[CategoryChange]       = DeriveJsonEncoder.gen[CategoryChange]
given JsonEncoder[FlowLink]             = DeriveJsonEncoder.gen[FlowLink]
given JsonEncoder[BudgetAccountBalance] = DeriveJsonEncoder.gen[BudgetAccountBalance]
given JsonEncoder[InsightApi.Balances]  = DeriveJsonEncoder.gen[InsightApi.Balances]
given JsonEncoder[Streak]               = DeriveJsonEncoder.gen[Streak]
given JsonEncoder[Recap]                = DeriveJsonEncoder.gen[Recap]
private final case class DayBalance(date: LocalDate, balanceMinor: Long) derives JsonEncoder
given JsonEncoder[(LocalDate, Long)] = JsonEncoder[DayBalance].contramap(DayBalance(_, _))

given JsonDecoder[MoneyApi.NewBudgetAccount] = DeriveJsonDecoder.gen[MoneyApi.NewBudgetAccount]
given JsonDecoder[MoneyApi.NewCategory]      = DeriveJsonDecoder.gen[MoneyApi.NewCategory]
given JsonDecoder[MoneyApi.NewPayee]         = DeriveJsonDecoder.gen[MoneyApi.NewPayee]
given JsonDecoder[MoneyApi.NewTransaction]   = DeriveJsonDecoder.gen[MoneyApi.NewTransaction]
given JsonDecoder[MoneyApi.NewRule]          = DeriveJsonDecoder.gen[MoneyApi.NewRule]
given JsonDecoder[BudgetPlanApi.NewBudget]   = DeriveJsonDecoder.gen[BudgetPlanApi.NewBudget]

given JsonDecoder[BudgetPlanApi.NewRecurringTransaction] =
  DeriveJsonDecoder.gen[BudgetPlanApi.NewRecurringTransaction]

given JsonDecoder[BudgetPlanApi.NewRejectedRecurringTransaction] =
  DeriveJsonDecoder.gen[BudgetPlanApi.NewRejectedRecurringTransaction]

given JsonDecoder[BudgetPlanApi.NewObjective] = DeriveJsonDecoder.gen[BudgetPlanApi.NewObjective]

final case class ExcludeFromStatsBody(ids: List[TransactionId], excluded: Boolean)
given JsonDecoder[ExcludeFromStatsBody] = DeriveJsonDecoder.gen[ExcludeFromStatsBody]

final case class DefaultTagsBody(tags: List[TagId], applyToExisting: Option[Boolean])
given JsonDecoder[DefaultTagsBody] = DeriveJsonDecoder.gen[DefaultTagsBody]

final case class ReviewedBody(ids: List[TransactionId])
given JsonDecoder[ReviewedBody] = DeriveJsonDecoder.gen[ReviewedBody]

final case class ToTransfersBody(
    ids: List[TransactionId],
    budgetAccountId: BudgetAccountId,
    dryRun: Option[Boolean]
)

given JsonDecoder[ToTransfersBody] = DeriveJsonDecoder.gen[ToTransfersBody]

final case class TransferPairsBody(pairs: List[MoneyApi.TransferPair])
given JsonDecoder[TransferPairsBody] = DeriveJsonDecoder.gen[TransferPairsBody]

/**
  * Without a date, the occurrence goes back to its scheduled day.
  */
final case class NextDateBody(date: Option[LocalDate])
given JsonDecoder[NextDateBody] = DeriveJsonDecoder.gen[NextDateBody]

final case class PeriodNoteBody(note: Option[String])
given JsonDecoder[PeriodNoteBody] = DeriveJsonDecoder.gen[PeriodNoteBody]

final case class RolloverResetBody(reset: Boolean)
given JsonDecoder[RolloverResetBody] = DeriveJsonDecoder.gen[RolloverResetBody]

final case class ArchiveBody(archived: Boolean)
given JsonDecoder[ArchiveBody] = DeriveJsonDecoder.gen[ArchiveBody]

final case class ShareBody(userId: Subject)
given JsonDecoder[ShareBody] = DeriveJsonDecoder.gen[ShareBody]

given JsonEncoder[MoneyApi.MergeReport] = DeriveJsonEncoder.gen[MoneyApi.MergeReport]

given JsonEncoder[TransactionTemplate] = DeriveJsonEncoder.gen[TransactionTemplate]

given JsonDecoder[MoneyApi.NewTransactionTemplate] =
  DeriveJsonDecoder.gen[MoneyApi.NewTransactionTemplate]

given JsonDecoder[MoneyApi.TemplateUse] = DeriveJsonDecoder.gen[MoneyApi.TemplateUse]

given JsonCodec[PivotDimension] = EnumCodec(PivotDimension.render, PivotDimension.parse)
given JsonEncoder[PivotColumn]  = DeriveJsonEncoder.gen[PivotColumn]
given JsonEncoder[PivotLine]    = DeriveJsonEncoder.gen[PivotLine]
given JsonEncoder[PivotTable]   = DeriveJsonEncoder.gen[PivotTable]

/**
  * What the one in the address becomes part of.
  */
final case class MergeCategoryBody(into: CategoryId)
given JsonDecoder[MergeCategoryBody] = DeriveJsonDecoder.gen[MergeCategoryBody]

final case class MergePayeeBody(into: PayeeId)
given JsonDecoder[MergePayeeBody] = DeriveJsonDecoder.gen[MergePayeeBody]

final case class MergeTagBody(into: TagId)
given JsonDecoder[MergeTagBody] = DeriveJsonDecoder.gen[MergeTagBody]

final case class MergeBudgetAccountBody(
    into: BudgetAccountId,
    deleteTransfersBetween: Option[Boolean]
)

given JsonDecoder[MergeBudgetAccountBody] = DeriveJsonDecoder.gen[MergeBudgetAccountBody]

final case class TagBody(name: Title)
given JsonDecoder[TagBody] = DeriveJsonDecoder.gen[TagBody]

final case class TagTargetBody(targetPct: Option[BigDecimal])
given JsonDecoder[TagTargetBody] = DeriveJsonDecoder.gen[TagTargetBody]

final case class PayBody(date: Option[LocalDate], amountMinor: Option[Long])
given JsonDecoder[PayBody] = DeriveJsonDecoder.gen[PayBody]
