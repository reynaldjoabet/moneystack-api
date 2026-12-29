package moneystack.service.budget

import java.time.LocalDate

import zio.*

import moneystack.http.request.budget.{NewTransaction, NewTransactionTemplate, TemplateUse}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.repository.budget.TransactionTemplateRepository
import resourceserver.model.jose.Subject
import BudgetChecks.*

/**
  * Templates for transactions that a user records often. A transaction made from one is like any
  * other: it goes through the same checks and rules, and doesn't change with the template.
  */
final class TransactionTemplateService(
    transactionTemplateRepository: TransactionTemplateRepository,
    money: MoneyService
) {

  private def newTransaction(
      transactionTemplate: TransactionTemplate,
      amountMinor: Long,
      toAmountMinor: Option[Long],
      date: LocalDate
  ): NewTransaction = NewTransaction(
    transactionTemplate.budgetAccountId,
    transactionTemplate.kind,
    amountMinor,
    date,
    transactionTemplate.title,
    transactionTemplate.note,
    transactionTemplate.categoryId,
    transactionTemplate.payeeId,
    // Without any, those of the category are used
    Option.when(transactionTemplate.tags.nonEmpty)(transactionTemplate.tags),
    None,
    transactionTemplate.toBudgetAccountId,
    toAmountMinor,
    None,
    None,
    None
  )

  def create(
      owner: Subject,
      newTransactionTemplate: NewTransactionTemplate
  ): IO[BudgetError, TransactionTemplate] =
    for {
      id                 <- newId
      now                <- Clock.instant
      transactionTemplate = TransactionTemplate(
                              TransactionTemplateId.assume(id),
                              owner,
                              newTransactionTemplate.name,
                              newTransactionTemplate.budgetAccountId,
                              newTransactionTemplate.kind,
                              newTransactionTemplate.amountMinor,
                              newTransactionTemplate.title,
                              newTransactionTemplate.note,
                              newTransactionTemplate.categoryId,
                              newTransactionTemplate.payeeId,
                              newTransactionTemplate.tags.getOrElse(Nil).distinct,
                              newTransactionTemplate.toBudgetAccountId,
                              now
                            )
      // As if it was used now. What is only known then gets any amount
      amountMinor = newTransactionTemplate.amountMinor.getOrElse(1L)
      _          <- money.checkTransaction(
             owner,
             newTransaction(
               transactionTemplate,
               amountMinor,
               newTransactionTemplate.toBudgetAccountId.map(_ => amountMinor),
               LocalDate.EPOCH
             )
           )
      created <-
        transactionTemplateRepository
          .create(transactionTemplate)
          .someOrFail(
            BudgetError.Invalid(
              s"a template named ${transactionTemplate.name} exists, or there are ${TransactionTemplate.MaxPerOwner} already"
            )
          )
    } yield created

  def list(owner: Subject): UIO[List[TransactionTemplate]] =
    transactionTemplateRepository.list(owner)

  def delete(
      owner: Subject,
      transactionTemplateId: TransactionTemplateId
  ): IO[BudgetError, Unit] =
    transactionTemplateRepository
      .delete(owner, transactionTemplateId)
      .flatMap(check(_, BudgetError.TransactionTemplateNotFound(transactionTemplateId)))

  /**
    * Records a transaction on `today`, unless `templateUse` has another day.
    */
  def use(
      owner: Subject,
      transactionTemplateId: TransactionTemplateId,
      templateUse: TemplateUse,
      today: LocalDate
  ): IO[BudgetError, Transaction] =
    for {
      transactionTemplate <-
        transactionTemplateRepository
          .find(owner, transactionTemplateId)
          .someOrFail(BudgetError.TransactionTemplateNotFound(transactionTemplateId))
      amountMinor <- found(
                       templateUse.amountMinor.orElse(transactionTemplate.amountMinor),
                       BudgetError.Invalid("the template has no amount, so amountMinor is needed")
                     )
      transaction <- money.addTransaction(
                       owner,
                       newTransaction(
                         transactionTemplate,
                         amountMinor,
                         templateUse.toAmountMinor,
                         templateUse.date.getOrElse(today)
                       )
                     )
    } yield transaction

}

object TransactionTemplateService {

  val layer: URLayer[TransactionTemplateRepository & MoneyService, TransactionTemplateService] =
    ZLayer.derive[TransactionTemplateService]

}
