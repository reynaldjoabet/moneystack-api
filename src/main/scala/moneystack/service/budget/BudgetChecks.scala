package moneystack.service.budget

import java.util.UUID

import zio.*

import moneystack.model.budget.BudgetError

/**
  * The small checks the budget services are written in.
  */
private[service] object BudgetChecks {

  inline def check(ok: Boolean, error: => BudgetError): IO[BudgetError, Unit] =
    if (ok) ZIO.unit else ZIO.fail(error)

  inline def found[A](value: Option[A], error: => BudgetError): IO[BudgetError, A] =
    ZIO.fromOption(value).orElseFail(error)

  /**
    * A new row id.
    */
  val uuid: UIO[UUID] = ZIO.succeed(UUID.randomUUID())

}
