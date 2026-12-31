package moneystack.repository.notification

import java.time.Instant

import zio.*

import moneystack.model.budget.{RecurringTransaction, RecurringTransactionId}
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.*
import moneystack.model.portfolio.ReachedPrice
import moneystack.repository.budget.BudgetPlanRepository
import moneystack.repository.portfolio.PriceAlertRepository
import resourceserver.infra.PostgresDatabase

/**
  * What the worker looks for by itself, for all users.
  */
final class ReminderRepository(database: PostgresDatabase) {

  /**
    * Those that go on, in the order of their ids, with the currency of their account.
    *
    * @param after
    *   the last one of the page before
    */
  def recurringTransactions(
      after: Option[RecurringTransactionId],
      limit: Int
  ): UIO[List[(RecurringTransaction, CurrencyCode)]] =
    database.connectOrDie(BudgetPlanRepository.activeRecurringTransactions(after, limit))

  def add(newNotifications: List[NewNotification], now: Instant): UIO[Int] =
    database.transactOrDie(NotificationRepository.add(newNotifications, now))

  /**
    * Tells the owners of the alerts whose price was reached, each once.
    *
    * @param notification
    *   what to tell
    * @return
    *   how many were found
    */
  def triggerPriceAlerts(limit: Int, now: Instant)(
      notification: ReachedPrice => NewNotification
  ): UIO[Int] =
    database.transactOrDie {
      val reachedPrices = PriceAlertRepository.trigger(limit, now)
      val _             = NotificationRepository.add(reachedPrices.map(notification), now)
      reachedPrices.size
    }

}
