package moneystack.service.budget

import java.util.UUID

import zio.*

import moneystack.model.budget.BudgetError

/**
  * The small checks the budget services are written in.
  */
private[service] object BudgetChecks {

  inline def check(ok: Boolean, budgetError: => BudgetError): IO[BudgetError, Unit] =
    if (ok) ZIO.unit else ZIO.fail(budgetError)

  inline def found[A](value: Option[A], budgetError: => BudgetError): IO[BudgetError, A] =
    ZIO.fromOption(value).orElseFail(budgetError)

  /**
    * A new row id.
    */
  val newId: UIO[UUID] = ZIO.succeed(UUID.randomUUID())

}
