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
import Steps.*

/**
  * Bank feed: imported transactions, the rules that match them, and categorising them into the
  * ledger.
  */
final class BankingService(database: CommonDatabase, posting: Posting) {

  import BankingService.*

  def rules: UIO[List[BankRule]] = database.run(BankingRepository.rules)

  def createRule(b: NewRule): IO[LedgerError, BankRule] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          _ <- BankRules.validate(b.conditions)
          a <- posting.chart.get(b.accountId).toRight(LedgerError.UnknownAccount(b.accountId))
          _ <- check(a.active, LedgerError.InactiveAccount(a.code))
          _ <- b.contactId.fold(unit)(id =>
                 ContactRepository.find(id).toRight(LedgerError.UnknownContact(id)).map(_ => ())
               )
        } yield BankingRepository.createRule(
          BankRule(
            BankRuleId.assume(UUID.randomUUID()),
            b.name,
            b.priority.getOrElse(100),
            b.applyTo,
            b.conjunction,
            b.conditions,
            b.accountId,
            b.contactId,
            b.autoCategorize,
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
      account: AccountId,
      rows: List[NewTransaction],
      by: Subject
  ): IO[LedgerError, ImportResult] =
    for {
      now   <- Clock.instant
      fresh <- database.runOrRollback {
                 for {
                   a <- posting.chart.get(account).toRight(LedgerError.UnknownAccount(account))
                   _ <- check(
                          a.accountType.isMoney,
                          LedgerError.WrongAccountType(a.code, "cash, bank or credit card")
                        )
                   _ <- check(rows.forall(_.amountMinor != 0L), LedgerError.ZeroTotal)
                 } yield BankingRepository.insertTransactions(
                   rows.map(r =>
                     BankTransaction(
                       BankTransactionId.assume(UUID.randomUUID()),
                       account,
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
      account: Option[AccountId],
      status: Option[BankTxStatus],
      limit: Int
  ): UIO[List[BankTransaction]] =
    database.run(BankingRepository.transactions(account, status, limit))

  def runRules(by: Subject): UIO[ImportResult] =
    database
      .run(BankingRepository.transactions(None, Some(BankTxStatus.Uncategorized), 10_000))
      .flatMap(applyRules(_, by))

  /**
    * Each transaction is categorised in a transaction of its own, so one that can't be posted (a
    * locked period) is reported in `failed` and doesn't undo the others.
    */
  private def applyRules(txs: List[BankTransaction], by: Subject): UIO[ImportResult] =
    database.run(BankingRepository.rules).flatMap { rules =>
      ZIO.foldLeft(txs)(ImportResult(0, 0, 0, 0, Nil)) { (acc, tx) =>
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
      account: AccountId,
      contact: Option[ContactId],
      by: Subject
  ): IO[LedgerError, BankTransaction] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart = posting.chart
        for {
          tx <- find(id)
          _  <- check(
                 tx.status == BankTxStatus.Uncategorized,
                 LedgerError.InvalidTransactionState(tx.status.key, "categorize")
               )
          bank  <- chart.get(tx.accountId).toRight(LedgerError.UnknownAccount(tx.accountId))
          rate  <- posting.rate(bank.currency, None, tx.date)
          postId = UUID.randomUUID()
          header = posting.header(
                     tx.date,
                     tx.externalId.flatMap(e => JournalRef.option(e.take(64))),
                     Some(FreeText.assume(tx.description)),
                     bank.currency,
                     rate,
                     JournalSource.BankTransaction,
                     Some(postId),
                     Some(by),
                     now
                   )
          amount = PriceMinor.assume(math.abs(tx.amountMinor))
          lines  =
            if (tx.isDeposit)
              List(
                JournalLine(tx.accountId, Side.Debit, amount, None),
                JournalLine(account, Side.Credit, amount, contact)
              )
            else
              List(
                JournalLine(account, Side.Debit, amount, contact),
                JournalLine(tx.accountId, Side.Credit, amount, None)
              )
          entry  <- posting.post(header, lines, chart)
          updated = tx.copy(
                      status = BankTxStatus.Categorized,
                      categoryAccountId = Some(account),
                      contactId = contact,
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
          tx      <- find(id)
          entryId <- tx.entryId
                       .filter(_ => tx.status == BankTxStatus.Categorized)
                       .toRight(LedgerError.InvalidTransactionState(tx.status.key, "uncategorize"))
          _      <- posting.reverse(entryId, tx.date, Some(by), posting.chart, now)
          updated =
            tx.copy(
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
        tx     <- find(id)
        _      <- check(tx.status == from, LedgerError.InvalidTransactionState(tx.status.key, action))
        updated = tx.copy(status = to)
        _       = BankingRepository.update(updated)
      } yield updated
    }

  private def find(id: BankTransactionId)(using DbTx): R[BankTransaction] =
    BankingRepository.findForUpdate(id).toRight(LedgerError.BankTransactionNotFound(id))

}

object BankingService {

  export BankingApi.*
}
