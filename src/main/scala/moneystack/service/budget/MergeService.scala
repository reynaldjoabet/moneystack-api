package moneystack.service.budget

import zio.*

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.MergeReport
import moneystack.repository.budget.MergeRepository
import resourceserver.model.jose.Subject
import BudgetChecks.check

/**
  * Merging two categories, payees, tags or accounts that turned out to be the same. It can't be
  * undone.
  */
final class MergeService(mergeRepository: MergeRepository) {

  private def different[A](from: A, into: A)(using CanEqual[A, A]): IO[BudgetError, Unit] =
    check(from != into, BudgetError.Invalid("it can't be merged into itself"))

  def mergeCategories(
      owner: Subject,
      from: CategoryId,
      into: CategoryId
  ): IO[BudgetError, MergeReport] =
    different(from, into) *> mergeRepository.mergeCategories(owner, from, into)

  def mergePayees(owner: Subject, from: PayeeId, into: PayeeId): IO[BudgetError, MergeReport] =
    different(from, into) *> mergeRepository.mergePayees(owner, from, into)

  def mergeTags(owner: Subject, from: TagId, into: TagId): IO[BudgetError, MergeReport] =
    different(from, into) *> mergeRepository.mergeTags(owner, from, into)

  def mergeBudgetAccounts(
      owner: Subject,
      from: BudgetAccountId,
      into: BudgetAccountId,
      deleteTransfersBetween: Boolean
  ): IO[BudgetError, MergeReport] =
    different(from, into) *>
      Clock.instant.flatMap(now =>
        mergeRepository.mergeBudgetAccounts(owner, from, into, deleteTransfersBetween, now)
      )

}

object MergeService {
  val layer: URLayer[MergeRepository, MergeService] = ZLayer.derive[MergeService]
}
