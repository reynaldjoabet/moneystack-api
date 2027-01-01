package moneystack.repository.budget

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.{Frequency, Title}
import moneystack.model.error.BudgetError
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import com.augustnagro.magnum.*
import moneystack.model.budget.*
import moneystack.repository.UserDatabase
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestDatabase

object BudgetPlanRepositorySpec extends ZIOSpecDefault {

  private val anna            = Subject.assume("anna")
  private val ben             = Subject.assume("ben")
  private val budgetAccountId = BudgetAccountId.assume(new UUID(0L, 1L))

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)

  private def recurringTransactionOf(owner: Subject) = RecurringTransaction(
    RecurringTransactionId.assume(new UUID(0L, 2L)),
    owner,
    RecurringTransactionKind.Bill,
    Title("Gym"),
    budgetAccountId,
    TransactionKind.Expense,
    500,
    None,
    None,
    None,
    Frequency.Monthly,
    1,
    date(7, 1),
    None,
    None,
    autoPay = false,
    3,
    0,
    active = true,
    Instant.EPOCH
  )

  def spec = suite("BudgetPlanRepository")(
    // The services only ask about the user's own accounts. This is for the day one of them doesn't
    test("transactions of somebody else in an account are neither suggested nor taken over") {
      for {
        database <- TestDatabase.scoped()
        _        <-
          database.transact {
            val _ =
              sql"INSERT INTO budget.accounts (id, owner_id, name, kind, currency) VALUES ($budgetAccountId, $anna, 'W', 'cash', 'USD')".update
                .run()
            sql"""INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, created_by)
                     SELECT gen_random_uuid(), $anna, $budgetAccountId, 'expense', 500, make_date(2026, month, 1), 'Gym', $anna
                     FROM generate_series(1, 6) AS month""".update.run()
          }
        budgetPlanRepository <-
          PostgresDatabase
            .scoped(database.config)
            .flatMap(UserDatabase.make)
            .map(BudgetPlanRepository(_))
        groupsOf =
          (owner: Subject) =>
            budgetPlanRepository
              .repeatedTransactionGroups(owner, List(budgetAccountId), date(1, 1), date(6, 30))
        annasGroups   <- groupsOf(anna)
        bensGroups    <- groupsOf(ben)
        transactionIds = annasGroups.flatMap(_.transactionIds)
        budgetError   <- budgetPlanRepository
                         .createRecurringTransaction(recurringTransactionOf(ben), transactionIds)
                         .flip
        nothingMade <- budgetPlanRepository.recurringTransactions(ben)
        _           <- budgetPlanRepository
               .createRecurringTransaction(recurringTransactionOf(anna), transactionIds)
        groupsAfterwards <- groupsOf(anna)
      } yield assertTrue(
        transactionIds.size == 6,
        bensGroups.isEmpty,
        budgetError == BudgetError.TransactionNotFound(transactionIds.head),
        nothingMade.isEmpty,
        groupsAfterwards.isEmpty
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(1.minute)

}
