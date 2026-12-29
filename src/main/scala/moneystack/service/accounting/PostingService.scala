package moneystack.service.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText
import moneystack.repository.accounting.{
  ExchangeRateRepository,
  JournalRepository,
  LedgerAccountRepository,
  PostingOutcome
}
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.{DbCon, DbTx}

/**
  * Journal posting shared by the services that write entries as part of a larger transaction
  * (documents, settlements, inventory, bank feed). Every step runs inside the caller's transaction
  * and answers a `Left` to roll it back.
  */
final class PostingService(val baseCurrency: CurrencyCode) {

  def chart(using DbCon): Map[LedgerAccountId, LedgerAccount] =
    LedgerAccountRepository.list.map(a => a.id -> a).toMap

  /**
    * Base currency is always 1; otherwise an explicit rate wins over the stored daily rate.
    */
  def rate(currency: CurrencyCode, explicit: Option[ExchangeRate], date: LocalDate)(using
      DbCon
  ): Either[LedgerError, ExchangeRate] =
    if (currency == baseCurrency) Right(ExchangeRate.One)
    else
      explicit
        .orElse(ExchangeRateRepository.rateOn(currency, date))
        .toRight(LedgerError.MissingExchangeRate(currency, date))

  /**
    * A header with a new id, written at `now`.
    */
  def header(
      date: LocalDate,
      reference: Option[JournalRef],
      memo: Option[FreeText],
      currency: CurrencyCode,
      exchangeRate: ExchangeRate,
      journalSource: JournalSource,
      sourceId: Option[UUID],
      by: Option[Subject],
      now: Instant
  ): JournalHeader =
    JournalHeader(
      JournalEntryId.assume(UUID.randomUUID()),
      date,
      reference,
      memo,
      currency,
      exchangeRate,
      journalSource,
      sourceId,
      by,
      now
    )

  /**
    * Validates and posts; anything but a fresh posting is an error.
    */
  def post(
      header: JournalHeader,
      journalLines: List[JournalLine],
      chart: Map[LedgerAccountId, LedgerAccount],
      allowInactive: Boolean = false
  )(using
      DbTx
  ): Either[LedgerError, JournalEntry] =
    Ledger.entry(header, journalLines, baseCurrency, chart, allowInactive).flatMap { journalEntry =>
      JournalRepository.post(journalEntry) match {
        case PostingOutcome.Posted(e) => Right(e)
        case PostingOutcome.Locked(l) =>
          Left(LedgerError.PeriodLocked(header.date, l.lockThrough))
        case PostingOutcome.Duplicate(existingId) =>
          val sourceId = header.sourceId.getOrElse(header.id.value)
          if (header.source == JournalSource.Reversal)
            Left(LedgerError.AlreadyReversed(JournalEntryId.assume(sourceId), existingId))
          else Left(LedgerError.DuplicatePosting(header.source, sourceId))
      }
    }

  /**
    * Posts the entry that cancels `entryId`, dated `date`.
    */
  def reverse(
      entryId: JournalEntryId,
      date: LocalDate,
      by: Option[Subject],
      chart: Map[LedgerAccountId, LedgerAccount],
      now: Instant
  )(using
      DbTx
  ): Either[LedgerError, JournalEntry] =
    JournalRepository.find(entryId).toRight(LedgerError.EntryNotFound(entryId)).flatMap {
      original =>
        val reversalJournalHeader = header(
          date,
          original.header.reference,
          Some(FreeText.assume(s"Reversal of entry ${entryId.value}")),
          original.header.currency,
          original.header.exchangeRate,
          JournalSource.Reversal,
          Some(entryId.value),
          by,
          now
        )
        post(reversalJournalHeader, Ledger.reversalOf(original), chart, allowInactive = true)
    }

}
