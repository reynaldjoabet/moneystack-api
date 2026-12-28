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

  def createRule(request: NewRule): IO[LedgerError, BankRule] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          _       <- BankRules.validate(request.conditions)
          account <- posting.chart
                       .get(request.accountId)
                       .toRight(LedgerError.UnknownAccount(request.accountId))
          _ <- check(account.active, LedgerError.InactiveAccount(account.code))
          _ <- request.contactId.fold(unit)(id =>
                 ContactRepository.find(id).toRight(LedgerError.UnknownContact(id)).map(_ => ())
               )
        } yield BankingRepository.createRule(
          BankRule(
            BankRuleId.assume(UUID.randomUUID()),
            request.name,
            request.priority.getOrElse(100),
            request.applyTo,
            request.conjunction,
            request.conditions,
            request.accountId,
            request.contactId,
            request.autoCategorize,
            active = true,
            now
          )
        )
      }
    }

  def setRuleActive(id: BankRuleId, active: Boolean): UIO[Boolean] =
    database.run(BankingRepository.setRuleActive(id, active))

  /**
    * Imports the rows not seen before (by external id), then runs the rules over the new ones.
    */
  def importTransactions(
      accountId: AccountId,
      rows: List[NewTransaction],
      by: Subject
  ): IO[LedgerError, ImportResult] =
    for {
      now   <- Clock.instant
      fresh <- database.runOrRollback {
                 for {
                   moneyAccount <-
                     posting.chart.get(accountId).toRight(LedgerError.UnknownAccount(accountId))
                   _ <-
                     check(
                       moneyAccount.accountType.isMoney,
                       LedgerError.WrongAccountType(moneyAccount.code, "cash, bank or credit card")
                     )
                   _ <- check(rows.forall(_.amountMinor != 0L), LedgerError.ZeroTotal)
                 } yield BankingRepository.insertTransactions(
                   rows.map(r =>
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
      applied <- applyRules(fresh, by)
    } yield applied.copy(imported = fresh.size, duplicates = rows.size - fresh.size)

  def transactions(
      accountId: Option[AccountId],
      status: Option[BankTxStatus],
      limit: Int
  ): UIO[List[BankTransaction]] =
    database.run(BankingRepository.transactions(accountId, status, limit))

  def runRules(by: Subject): UIO[ImportResult] =
    database
      .run(BankingRepository.transactions(None, Some(BankTxStatus.Uncategorized), 10_000))
      .flatMap(applyRules(_, by))

  /**
    * Each transaction is categorised in a transaction of its own, so one that can't be posted (a
    * locked period) is reported in `failed` and doesn't undo the others.
    */
  private def applyRules(transactions: List[BankTransaction], by: Subject): UIO[ImportResult] =
    database.run(BankingRepository.rules).flatMap { rules =>
      ZIO.foldLeft(transactions)(ImportResult(0, 0, 0, 0, Nil)) { (acc, tx) =>
        BankRules.firstMatch(rules, tx) match {
          case None =>
            database.run(BankingRepository.setRule(tx.id, None)).when(tx.ruleId.isDefined).as(acc)
          case Some(rule) =>
            database.run(BankingRepository.setRule(tx.id, Some(rule.id))) *> {
              if (!rule.autoCategorize) ZIO.succeed(acc.copy(matched = acc.matched + 1))
              else
                categorize(tx.id, rule.accountId, rule.contactId, by).fold(
                  err =>
                    acc.copy(
                      matched = acc.matched + 1,
                      failed = acc.failed :+ (tx.id -> err.toString)
                    ),
                  _ => acc.copy(matched = acc.matched + 1, categorized = acc.categorized + 1)
                )
            }
        }
      }
    }

  def categorize(
      id: BankTransactionId,
      accountId: AccountId,
      contactId: Option[ContactId],
      by: Subject
  ): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          transaction <- find(id)
          _           <- check(
                 transaction.status == BankTxStatus.Uncategorized,
                 LedgerError.InvalidTransactionState(transaction.status.key, "categorize")
               )
          bank <- chart
                    .get(transaction.accountId)
                    .toRight(LedgerError.UnknownAccount(transaction.accountId))
          rate  <- posting.rate(bank.currency, None, transaction.date)
          postId = UUID.randomUUID()
          header = posting.header(
                     transaction.date,
                     transaction.externalId.flatMap(e => JournalRef.option(e.take(64))),
                     Some(FreeText.assume(transaction.description)),
                     bank.currency,
                     rate,
                     JournalSource.BankTransaction,
                     Some(postId),
                     Some(by),
                     now
                   )
          amount = PriceMinor.assume(math.abs(transaction.amountMinor))
          lines  =
            if (transaction.isDeposit)
              List(
                JournalLine(transaction.accountId, Side.Debit, amount, None),
                JournalLine(accountId, Side.Credit, amount, contactId)
              )
            else
              List(
                JournalLine(accountId, Side.Debit, amount, contactId),
                JournalLine(transaction.accountId, Side.Credit, amount, None)
              )
          entry  <- posting.post(header, lines, chart)
          updated = transaction.copy(
                      status = BankTxStatus.Categorized,
                      categoryAccountId = Some(accountId),
                      contactId = contactId,
                      entryId = Some(entry.header.id),
                      postingId = Some(postId)
                    )
          _ = BankingRepository.update(updated)
        } yield updated
      }
    }

  def uncategorize(id: BankTransactionId, by: Subject): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          transaction <- find(id)
          entryId     <-
            transaction.entryId
              .filter(_ => transaction.status == BankTxStatus.Categorized)
              .toRight(LedgerError.InvalidTransactionState(transaction.status.key, "uncategorize"))
          _      <- posting.reverse(entryId, transaction.date, Some(by), posting.chart, now)
          updated =
            transaction.copy(
              status = BankTxStatus.Uncategorized,
              categoryAccountId = None,
              contactId = None,
              entryId = None,
              postingId = None
            )
          _ = BankingRepository.update(updated)
        } yield updated
      }
    }

  def exclude(id: BankTransactionId): IO[LedgerError, BankTransaction] =
    transition(id, BankTxStatus.Uncategorized, BankTxStatus.Excluded, "exclude")

  def restore(id: BankTransactionId): IO[LedgerError, BankTransaction] =
    transition(id, BankTxStatus.Excluded, BankTxStatus.Uncategorized, "restore")

  private def transition(
      id: BankTransactionId,
      from: BankTxStatus,
      to: BankTxStatus,
      action: String
  ): IO[LedgerError, BankTransaction] =
    database.runOrRollback {
      for {
        transaction <- find(id)
        _           <- check(
               transaction.status == from,
               LedgerError.InvalidTransactionState(transaction.status.key, action)
             )
        updated = transaction.copy(status = to)
        _       = BankingRepository.update(updated)
      } yield updated
    }

  private def find(id: BankTransactionId)(using DbTx): R[BankTransaction] =
    BankingRepository.findForUpdate(id).toRight(LedgerError.BankTransactionNotFound(id))

}

object BankingService {

  export BankingApi.*
}
