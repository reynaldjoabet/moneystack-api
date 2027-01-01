package moneystack.service.budget

import java.time.LocalDate

import zio.*

import moneystack.http.request.budget.{
  CreateTransactionTemplateRequest,
  SaveTransactionRequest,
  UseTemplateRequest
}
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

  private def saveTransactionRequest(
      transactionTemplate: TransactionTemplate,
      amountMinor: Long,
      toAmountMinor: Option[Long],
      date: LocalDate
  ): SaveTransactionRequest = SaveTransactionRequest(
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
      createTransactionTemplateRequest: CreateTransactionTemplateRequest
  ): IO[BudgetError, TransactionTemplate] =
    for {
      id                 <- newId
      now                <- Clock.instant
      transactionTemplate = TransactionTemplate(
                              TransactionTemplateId.assume(id),
                              owner,
                              createTransactionTemplateRequest.name,
                              createTransactionTemplateRequest.budgetAccountId,
                              createTransactionTemplateRequest.kind,
                              createTransactionTemplateRequest.amountMinor,
                              createTransactionTemplateRequest.title,
                              createTransactionTemplateRequest.note,
                              createTransactionTemplateRequest.categoryId,
                              createTransactionTemplateRequest.payeeId,
                              createTransactionTemplateRequest.tags.getOrElse(Nil).distinct,
                              createTransactionTemplateRequest.toBudgetAccountId,
                              now
                            )
      // As if it was used now. What is only known then gets any amount
      amountMinor = createTransactionTemplateRequest.amountMinor.getOrElse(1L)
      _          <- money.checkTransaction(
             owner,
             saveTransactionRequest(
               transactionTemplate,
               amountMinor,
               createTransactionTemplateRequest.toBudgetAccountId.map(_ => amountMinor),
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
    * Records a transaction on `today`, unless `useTemplateRequest` has another day.
    */
  def use(
      owner: Subject,
      transactionTemplateId: TransactionTemplateId,
      useTemplateRequest: UseTemplateRequest,
      today: LocalDate
  ): IO[BudgetError, Transaction] =
    for {
      transactionTemplate <-
        transactionTemplateRepository
          .find(owner, transactionTemplateId)
          .someOrFail(BudgetError.TransactionTemplateNotFound(transactionTemplateId))
      amountMinor <- found(
                       useTemplateRequest.amountMinor.orElse(transactionTemplate.amountMinor),
                       BudgetError.Invalid("the template has no amount, so amountMinor is needed")
                     )
      transaction <- money.addTransaction(
                       owner,
                       saveTransactionRequest(
                         transactionTemplate,
                         amountMinor,
                         useTemplateRequest.toAmountMinor,
                         useTemplateRequest.date.getOrElse(today)
                       )
                     )
    } yield transaction

}

object TransactionTemplateService {

  val layer: URLayer[TransactionTemplateRepository & MoneyService, TransactionTemplateService] =
    ZLayer.derive[TransactionTemplateService]

}
