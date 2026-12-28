package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.BankingApi
import moneystack.model.money.PriceMinor
import moneystack.model.text.FreeText
import moneystack.repository.accounting.{BankingRepository, ContactRepository}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbTx
import AccountingChecks.*

/**
  * Bank feed: imported transactions, the rules that match them, and categorising them into the
  * ledger.
  */
final class BankingService(database: CommonDatabase, posting: PostingService) {

  import BankingService.*

  def rules: UIO[List[BankRule]] = database.run(BankingRepository.rules)

  def createRule(newRule: NewRule): IO[LedgerError, BankRule] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          _       <- BankRules.validate(newRule.conditions)
          account <- posting.chart
                       .get(newRule.accountId)
                       .toRight(LedgerError.UnknownAccount(newRule.accountId))
          _ <- check(account.active, LedgerError.InactiveAccount(account.code))
          _ <- newRule.contactId.fold(unit)(contactId =>
                 ContactRepository
                   .find(contactId)
                   .toRight(LedgerError.UnknownContact(contactId))
                   .map(_ => ())
               )
        } yield BankingRepository.createRule(
          BankRule(
            BankRuleId.assume(UUID.randomUUID()),
            newRule.name,
            newRule.priority.getOrElse(100),
            newRule.applyTo,
            newRule.conjunction,
            newRule.conditions,
            newRule.accountId,
            newRule.contactId,
            newRule.autoCategorize,
            active = true,
            now
          )
        )
      }
    }

  def setRuleActive(bankRuleId: BankRuleId, active: Boolean): UIO[Boolean] =
    database.run(BankingRepository.setRuleActive(bankRuleId, active))

  /**
    * Imports the rows not seen before (by external id), then runs the rules over the new ones.
    */
  def importTransactions(
      accountId: AccountId,
      newTransactions: List[NewTransaction],
      by: Subject
  ): IO[LedgerError, ImportResult] =
    for {
      now                   <- Clock.instant
      freshBankTransactions <- database.runOrRollback {
                                 for {
                                   moneyAccount <-
                                     posting.chart
                                       .get(accountId)
                                       .toRight(LedgerError.UnknownAccount(accountId))
                                   _ <-
                                     check(
                                       moneyAccount.accountType.isMoney,
                                       LedgerError.WrongAccountType(
                                         moneyAccount.code,
                                         "cash, bank or credit card"
                                       )
                                     )
                                   _ <- check(
                                          newTransactions.forall(_.amountMinor != 0L),
                                          LedgerError.ZeroTotal
                                        )
                                 } yield BankingRepository.insertTransactions(
                                   newTransactions.map(r =>
                                     BankTransaction(
                                       BankTransactionId.assume(UUID.randomUUID()),
                                       accountId,
                                       r.date,
                                       r.description,
                                       r.amountMinor,
                                       r.externalId,
                                       BankTxStatus.Uncategorized,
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
      duplicates = newTransactions.size - freshBankTransactions.size
    )

  def transactions(
      accountId: Option[AccountId],
      bankTxStatus: Option[BankTxStatus],
      limit: Int
  ): UIO[List[BankTransaction]] =
    database.run(BankingRepository.transactions(accountId, bankTxStatus, limit))

  def runRules(by: Subject): UIO[ImportResult] =
    database
      .run(BankingRepository.transactions(None, Some(BankTxStatus.Uncategorized), 10_000))
      .flatMap(applyRules(_, by))

  /**
    * Each transaction is categorised in a transaction of its own, so one that can't be posted (a
    * locked period) is reported in `failed` and doesn't undo the others.
    */
  private def applyRules(bankTransactions: List[BankTransaction], by: Subject): UIO[ImportResult] =
    database.run(BankingRepository.rules).flatMap { bankRules =>
      ZIO.foldLeft(bankTransactions)(ImportResult(0, 0, 0, 0, Nil)) { (importResult, tx) =>
        BankRules.firstMatch(bankRules, tx) match {
          case None =>
            database
              .run(BankingRepository.setRule(tx.id, None))
              .when(tx.ruleId.isDefined)
              .as(importResult)
          case Some(bankRule) =>
            database.run(BankingRepository.setRule(tx.id, Some(bankRule.id))) *> {
              if (!bankRule.autoCategorize)
                ZIO.succeed(importResult.copy(matched = importResult.matched + 1))
              else
                categorize(tx.id, bankRule.accountId, bankRule.contactId, by).fold(
                  ledgerError =>
                    importResult.copy(
                      matched = importResult.matched + 1,
                      failed = importResult.failed :+ (tx.id -> ledgerError.toString)
                    ),
                  _ =>
                    importResult.copy(
                      matched = importResult.matched + 1,
                      categorized = importResult.categorized + 1
                    )
                )
            }
        }
      }
    }

  def categorize(
      bankTransactionId: BankTransactionId,
      accountId: AccountId,
      contactId: Option[ContactId],
      by: Subject
  ): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          bankTransaction <- find(bankTransactionId)
          _               <- check(
                 bankTransaction.status == BankTxStatus.Uncategorized,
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
                JournalLine(accountId, Side.Credit, amount, contactId)
              )
            else
              List(
                JournalLine(accountId, Side.Debit, amount, contactId),
                JournalLine(bankTransaction.accountId, Side.Credit, amount, None)
              )
          journalEntry          <- posting.post(header, journalLines, chart)
          updatedBankTransaction = bankTransaction.copy(
                                     status = BankTxStatus.Categorized,
                                     categoryAccountId = Some(accountId),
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
      database.runOrRollback {
        for {
          bankTransaction <- find(bankTransactionId)
          entryId         <-
            bankTransaction.entryId
              .filter(_ => bankTransaction.status == BankTxStatus.Categorized)
              .toRight(
                LedgerError.InvalidTransactionState(bankTransaction.status.key, "uncategorize")
              )
          _                     <- posting.reverse(entryId, bankTransaction.date, Some(by), posting.chart, now)
          updatedBankTransaction =
            bankTransaction.copy(
              status = BankTxStatus.Uncategorized,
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
    transition(bankTransactionId, BankTxStatus.Uncategorized, BankTxStatus.Excluded, "exclude")

  def restore(bankTransactionId: BankTransactionId): IO[LedgerError, BankTransaction] =
    transition(bankTransactionId, BankTxStatus.Excluded, BankTxStatus.Uncategorized, "restore")

  private def transition(
      bankTransactionId: BankTransactionId,
      fromBankTxStatus: BankTxStatus,
      toBankTxStatus: BankTxStatus,
      action: String
  ): IO[LedgerError, BankTransaction] =
    database.runOrRollback {
      for {
        bankTransaction <- find(bankTransactionId)
        _               <- check(
               bankTransaction.status == fromBankTxStatus,
               LedgerError.InvalidTransactionState(bankTransaction.status.key, action)
             )
        updatedBankTransaction = bankTransaction.copy(status = toBankTxStatus)
        _                      = BankingRepository.update(updatedBankTransaction)
      } yield updatedBankTransaction
    }

  private def find(bankTransactionId: BankTransactionId)(using DbTx): R[BankTransaction] =
    BankingRepository
      .findForUpdate(bankTransactionId)
      .toRight(LedgerError.BankTransactionNotFound(bankTransactionId))

}

object BankingService {

  export BankingApi.*
}
