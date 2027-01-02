package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{CreateBankRuleRequest, NewBankTransaction}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.PriceMinor
import moneystack.model.FreeText
import moneystack.repository.accounting.{BankingRepository, ContactRepository}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbTx
import AccountingChecks.*

/**
  * Bank feed: imported transactions, the rules that match them, and categorising them into the
  * ledger.
  */
final class BankingService(database: UserDatabase, posting: PostingService) {

  def rules: UIO[List[BankRule]] = database.connectWithoutUser(BankingRepository.rules)

  def createRule(createBankRuleRequest: CreateBankRuleRequest): IO[LedgerError, BankRule] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          _             <- BankRules.validate(createBankRuleRequest.conditions)
          ledgerAccount <- posting.chart
                             .get(createBankRuleRequest.accountId)
                             .toRight(LedgerError.UnknownAccount(createBankRuleRequest.accountId))
          _ <- check(ledgerAccount.active, LedgerError.InactiveAccount(ledgerAccount.code))
          _ <- createBankRuleRequest.contactId.fold(unit)(contactId =>
                 ContactRepository
                   .find(contactId)
                   .toRight(LedgerError.UnknownContact(contactId))
                   .map(_ => ())
               )
        } yield BankingRepository.createRule(
          BankRule(
            BankRuleId.assume(UUID.randomUUID()),
            createBankRuleRequest.name,
            createBankRuleRequest.priority.getOrElse(100),
            createBankRuleRequest.applyTo,
            createBankRuleRequest.conjunction,
            createBankRuleRequest.conditions,
            createBankRuleRequest.accountId,
            createBankRuleRequest.contactId,
            createBankRuleRequest.autoCategorize,
            active = true,
            now
          )
        )
      }
    }

  def setRuleActive(bankRuleId: BankRuleId, active: Boolean): UIO[Boolean] =
    database.connectWithoutUser(BankingRepository.setRuleActive(bankRuleId, active))

  /**
    * Imports the rows not seen before (by external id), then runs the rules over the new ones.
    */
  def importTransactions(
      ledgerAccountId: LedgerAccountId,
      newBankTransactions: List[NewBankTransaction],
      by: Subject
  ): IO[LedgerError, BankTransactionImportReport] =
    for {
      now                   <- Clock.instant
      freshBankTransactions <- database.transactOrRollbackWithoutUser {
                                 for {
                                   moneyAccount <-
                                     posting.chart
                                       .get(ledgerAccountId)
                                       .toRight(LedgerError.UnknownAccount(ledgerAccountId))
                                   _ <-
                                     check(
                                       moneyAccount.accountType.isMoney,
                                       LedgerError.WrongAccountType(
                                         moneyAccount.code,
                                         "cash, bank or credit card"
                                       )
                                     )
                                   _ <- check(
                                          newBankTransactions.forall(_.amountMinor != 0L),
                                          LedgerError.ZeroTotal
                                        )
                                 } yield BankingRepository.insertTransactions(
                                   newBankTransactions.map(r =>
                                     BankTransaction(
                                       BankTransactionId.assume(UUID.randomUUID()),
                                       ledgerAccountId,
                                       r.date,
                                       r.description,
                                       r.amountMinor,
                                       r.externalId,
                                       BankTransactionStatus.Uncategorized,
                                       None,
                                       None,
                                       None,
                                       None,
                                       None,
                                       now
                                     )
                                   )
                                 )
                               }
      applied <- applyRules(freshBankTransactions, by)
    } yield applied.copy(
      imported = freshBankTransactions.size,
      duplicates = newBankTransactions.size - freshBankTransactions.size
    )

  def transactions(
      ledgerAccountId: Option[LedgerAccountId],
      bankTransactionStatus: Option[BankTransactionStatus],
      limit: Int
  ): UIO[List[BankTransaction]] =
    database.connectWithoutUser(
      BankingRepository.transactions(ledgerAccountId, bankTransactionStatus, limit)
    )

  def runRules(by: Subject): UIO[BankTransactionImportReport] =
    database
      .connectWithoutUser(
        BankingRepository.transactions(None, Some(BankTransactionStatus.Uncategorized), 10_000)
      )
      .flatMap(applyRules(_, by))

  /**
    * Each transaction is categorised in a transaction of its own, so one that can't be posted (a
    * locked period) is reported in `failed` and doesn't undo the others.
    */
  private def applyRules(
      bankTransactions: List[BankTransaction],
      by: Subject
  ): UIO[BankTransactionImportReport] =
    database.connectWithoutUser(BankingRepository.rules).flatMap { bankRules =>
      ZIO.foldLeft(bankTransactions)(BankTransactionImportReport(0, 0, 0, 0, Nil)) {
        (bankTransactionImportReport, tx) =>
          BankRules.firstMatch(bankRules, tx) match {
            case None =>
              database
                .connectWithoutUser(BankingRepository.setRule(tx.id, None))
                .when(tx.ruleId.isDefined)
                .as(bankTransactionImportReport)
            case Some(bankRule) =>
              database.connectWithoutUser(BankingRepository.setRule(tx.id, Some(bankRule.id))) *> {
                if (!bankRule.autoCategorize)
                  ZIO.succeed(
                    bankTransactionImportReport
                      .copy(matched = bankTransactionImportReport.matched + 1)
                  )
                else
                  categorize(tx.id, bankRule.accountId, bankRule.contactId, by).fold(
                    ledgerError =>
                      bankTransactionImportReport.copy(
                        matched = bankTransactionImportReport.matched + 1,
                        failed =
                          bankTransactionImportReport.failed :+ (tx.id -> ledgerError.toString)
                      ),
                    _ =>
                      bankTransactionImportReport.copy(
                        matched = bankTransactionImportReport.matched + 1,
                        categorized = bankTransactionImportReport.categorized + 1
                      )
                  )
              }
          }
      }
    }

  def categorize(
      bankTransactionId: BankTransactionId,
      ledgerAccountId: LedgerAccountId,
      contactId: Option[ContactId],
      by: Subject
  ): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart = posting.chart
        for {
          bankTransaction <- find(bankTransactionId)
          _               <- check(
                 bankTransaction.status == BankTransactionStatus.Uncategorized,
                 LedgerError.InvalidTransactionState(bankTransaction.status.key, "categorize")
               )
          bank <- chart
                    .get(bankTransaction.accountId)
                    .toRight(LedgerError.UnknownAccount(bankTransaction.accountId))
          exchangeRate <- posting.rate(bank.currency, None, bankTransaction.date)
          postId        = UUID.randomUUID()
          header        = posting.header(
                     bankTransaction.date,
                     bankTransaction.externalId.flatMap(e => JournalRef.option(e.take(64))),
                     Some(FreeText.assume(bankTransaction.description)),
                     bank.currency,
                     exchangeRate,
                     JournalSource.BankTransaction,
                     Some(postId),
                     Some(by),
                     now
                   )
          amount       = PriceMinor.assume(math.abs(bankTransaction.amountMinor))
          journalLines =
            if (bankTransaction.isDeposit)
              List(
                JournalLine(bankTransaction.accountId, Side.Debit, amount, None),
                JournalLine(ledgerAccountId, Side.Credit, amount, contactId)
              )
            else
              List(
                JournalLine(ledgerAccountId, Side.Debit, amount, contactId),
                JournalLine(bankTransaction.accountId, Side.Credit, amount, None)
              )
          journalEntry          <- posting.post(header, journalLines, chart)
          updatedBankTransaction = bankTransaction.copy(
                                     status = BankTransactionStatus.Categorized,
                                     categoryAccountId = Some(ledgerAccountId),
                                     contactId = contactId,
                                     entryId = Some(journalEntry.header.id),
                                     postingId = Some(postId)
                                   )
          _ = BankingRepository.update(updatedBankTransaction)
        } yield updatedBankTransaction
      }
    }

  def uncategorize(
      bankTransactionId: BankTransactionId,
      by: Subject
  ): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          bankTransaction <- find(bankTransactionId)
          entryId         <-
            bankTransaction.entryId
              .filter(_ => bankTransaction.status == BankTransactionStatus.Categorized)
              .toRight(
                LedgerError.InvalidTransactionState(bankTransaction.status.key, "uncategorize")
              )
          _                     <- posting.reverse(entryId, bankTransaction.date, Some(by), posting.chart, now)
          updatedBankTransaction =
            bankTransaction.copy(
              status = BankTransactionStatus.Uncategorized,
              categoryAccountId = None,
              contactId = None,
              entryId = None,
              postingId = None
            )
          _ = BankingRepository.update(updatedBankTransaction)
        } yield updatedBankTransaction
      }
    }

  def exclude(bankTransactionId: BankTransactionId): IO[LedgerError, BankTransaction] =
    transition(
      bankTransactionId,
      BankTransactionStatus.Uncategorized,
      BankTransactionStatus.Excluded,
      "exclude"
    )

  def restore(bankTransactionId: BankTransactionId): IO[LedgerError, BankTransaction] =
    transition(
      bankTransactionId,
      BankTransactionStatus.Excluded,
      BankTransactionStatus.Uncategorized,
      "restore"
    )

  private def transition(
      bankTransactionId: BankTransactionId,
      fromBankTransactionStatus: BankTransactionStatus,
      toBankTransactionStatus: BankTransactionStatus,
      action: String
  ): IO[LedgerError, BankTransaction] =
    database.transactOrRollbackWithoutUser {
      for {
        bankTransaction <- find(bankTransactionId)
        _               <- check(
               bankTransaction.status == fromBankTransactionStatus,
               LedgerError.InvalidTransactionState(bankTransaction.status.key, action)
             )
        updatedBankTransaction = bankTransaction.copy(status = toBankTransactionStatus)
        _                      = BankingRepository.update(updatedBankTransaction)
      } yield updatedBankTransaction
    }

  private def find(
      bankTransactionId: BankTransactionId
  )(using DbTx): LedgerResult[BankTransaction] =
    BankingRepository
      .findForUpdate(bankTransactionId)
      .toRight(LedgerError.BankTransactionNotFound(bankTransactionId))

}
