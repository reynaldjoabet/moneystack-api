package moneystack.service.notification

import java.time.{Instant, LocalDate, ZoneOffset}

import zio.*

import moneystack.model.budget.{Periods, RecurringTransaction, RecurringTransactionId}
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.{NewNotification, NotificationKind}
import moneystack.model.portfolio.ReachedPrice
import moneystack.repository.notification.ReminderRepository

/**
  * Finds what users should be told although nobody did anything: a payment that is due soon, and a
  * price that was reached. Doing it again tells nothing twice.
  */
final class ReminderService(reminderRepository: ReminderRepository) {

  import ReminderService.*

  /**
    * @return
    *   how many notifications are new
    */
  val remind: UIO[Int] = Clock.instant.flatMap(now =>
    (remindOfPayments(now, None, 0) <*> triggerPriceAlerts(now, 0)).map(_ + _)
  )

  private def remindOfPayments(
      now: Instant,
      after: Option[RecurringTransactionId],
      before: Int
  ): UIO[Int] = {
    val today = now.atZone(ZoneOffset.UTC).toLocalDate
    for {
      page  <- reminderRepository.recurringTransactions(after, PageSize)
      added <- reminderRepository.add(
                 page.flatMap((recurringTransaction, currency) =>
                   paymentReminder(recurringTransaction, currency, today)
                 ),
                 now
               )
      all <- if (page.size < PageSize) ZIO.succeed(before + added)
             else
               remindOfPayments(
                 now,
                 page.lastOption.map((recurringTransaction, _) => recurringTransaction.id),
                 before + added
               )
    } yield all
  }

  private def triggerPriceAlerts(now: Instant, before: Int): UIO[Int] =
    reminderRepository.triggerPriceAlerts(PageSize, now)(priceNotification).flatMap { found =>
      if (found < PageSize) ZIO.succeed(before + found) else triggerPriceAlerts(now, before + found)
    }

}

object ReminderService {

  private val PageSize = 500

  /**
    * From the day that the owner chose until the day it is due. None for one that is late: the
    * reminder came before.
    */
  private[notification] def paymentReminder(
      recurringTransaction: RecurringTransaction,
      currency: CurrencyCode,
      today: LocalDate
  ): Option[NewNotification] =
    Periods
      .nextDue(recurringTransaction)
      .filter(due =>
        !due.isBefore(today) &&
          !due.isAfter(today.plusDays(recurringTransaction.remindDaysBefore.toLong))
      )
      .map(due =>
        NewNotification(
          recurringTransaction.ownerId,
          NotificationKind.PaymentReminder,
          s"${recurringTransaction.title} is due on $due",
          Some(s"${BigDecimal(recurringTransaction.amountMinor, 2)} $currency"),
          Some(recurringTransaction.id.value),
          s"payment:${recurringTransaction.id.value}:${recurringTransaction.nextIndex}:$due"
        )
      )

  private def priceNotification(reachedPrice: ReachedPrice): NewNotification =
    NewNotification(
      reachedPrice.ownerId,
      NotificationKind.PriceAlert,
      s"${reachedPrice.symbol} is ${reachedPrice.direction.key} ${plain(reachedPrice.price)} ${reachedPrice.currency}",
      Some(s"${plain(reachedPrice.close)} ${reachedPrice.currency} on ${reachedPrice.date}"),
      Some(reachedPrice.id.value),
      s"price:${reachedPrice.id.value}"
    )

  private def plain(amount: BigDecimal): String =
    amount.bigDecimal.stripTrailingZeros.toPlainString

}
