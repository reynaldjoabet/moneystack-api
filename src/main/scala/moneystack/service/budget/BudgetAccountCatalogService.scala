package moneystack.service.budget

import zio.{Tag as _, *}

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreateCategoryRequest,
  CreatePayeeRequest
}
import moneystack.http.response.budget.{BudgetAccountView, DefaultTags}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.FxQuote
import moneystack.model.Title
import moneystack.repository.budget.{BudgetAccountRepository, CatalogRepository}
import resourceserver.model.jose.Subject
import BudgetChecks.*

/**
  * Budget accounts (including household sharing/invitations), categories, payees, tags, and shared
  * budget FX rates.
  */
private[budget] final class BudgetAccountCatalogService(
    budgetAccountRepository: BudgetAccountRepository,
    catalog: CatalogRepository
) {

  // ---- accounts ----

  def budgetAccounts(user: Subject): UIO[List[BudgetAccountView]] =
    budgetAccountRepository
      .owned(user)
      .zipWith(budgetAccountRepository.sharedWith(user))((o, s) =>
        o.map(BudgetAccountView(_, false)) ++ s.map(BudgetAccountView(_, true))
      )

  def accessibleBudgetAccounts(user: Subject): UIO[List[BudgetAccount]] =
    budgetAccounts(user).map(_.map(_.budgetAccount))

  def createBudgetAccount(
      owner: Subject,
      createBudgetAccountRequest: CreateBudgetAccountRequest
  ): UIO[BudgetAccount] =
    for {
      id            <- newId
      now           <- Clock.instant
      budgetAccount <- budgetAccountRepository.create(
                         BudgetAccount(
                           BudgetAccountId.assume(id),
                           owner,
                           createBudgetAccountRequest.name,
                           createBudgetAccountRequest.kind,
                           createBudgetAccountRequest.currency,
                           createBudgetAccountRequest.openingBalanceMinor.getOrElse(0L),
                           archived = false,
                           now
                         )
                       )
      _ <- seedCategories(owner)
    } yield budgetAccount

  def newCategories(
      owner: Subject,
      wanted: List[(String, CategoryKind)]
  ): UIO[List[Category]] =
    ZIO.foreach(wanted)((name, categoryKind) =>
      newId.map(id =>
        Category(
          CategoryId.assume(id),
          owner,
          Title.assume(name.take(200)),
          categoryKind,
          None,
          None,
          archived = false
        )
      )
    )

  private def seedCategories(owner: Subject): UIO[Unit] =
    newCategories(owner, MoneyService.DefaultCategories).flatMap(catalog.ensureCategories(owner, _))

  def setBudgetAccountArchived(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      archived: Boolean
  ): UIO[Option[BudgetAccount]] =
    budgetAccountRepository.setArchived(owner, budgetAccountId, archived)

  def ownedBudgetAccount(
      owner: Subject,
      budgetAccountId: BudgetAccountId
  ): IO[BudgetError, BudgetAccount] =
    budgetAccountRepository
      .owned(owner)
      .flatMap(budgetAccounts =>
        found(
          budgetAccounts.find(_.id == budgetAccountId),
          BudgetError.BudgetAccountNotFound(budgetAccountId)
        )
      )

  def shareBudgetAccount(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      member: Subject
  ): IO[BudgetError, Unit] =
    for {
      _   <- ownedBudgetAccount(owner, budgetAccountId)
      _   <- check(member != owner, BudgetError.Invalid("an account can't be shared with its owner"))
      now <- Clock.instant
      _   <- budgetAccountRepository
             .invite(owner, BudgetAccountShare(budgetAccountId, member, now))
             .flatMap(check(_, BudgetError.TooManyInvitations))
    } yield ()

  def invitations(user: Subject): UIO[List[BudgetAccountInvitation]] =
    budgetAccountRepository.invitations(user)

  def acceptInvitation(user: Subject, budgetAccountId: BudgetAccountId): IO[BudgetError, Unit] =
    Clock.instant
      .flatMap(now =>
        budgetAccountRepository.accept(BudgetAccountShare(budgetAccountId, user, now))
      )
      .flatMap(ZIO.fromEither(_))

  def unshareBudgetAccount(
      user: Subject,
      budgetAccountId: BudgetAccountId,
      member: Subject
  ): IO[BudgetError, Unit] =
    if (user == member)
      budgetAccountRepository
        .unshare(user, budgetAccountId, user)
        .flatMap(left => check(left, BudgetError.BudgetAccountNotFound(budgetAccountId)))
    else
      ownedBudgetAccount(user, budgetAccountId) *> budgetAccountRepository
        .unshare(user, budgetAccountId, member)
        .unit

  // ---- catalogue ----

  def categories(owner: Subject): UIO[List[Category]] = catalog.categories(owner)

  def createCategory(
      owner: Subject,
      createCategoryRequest: CreateCategoryRequest
  ): IO[BudgetError, Category] =
    catalog.categories(owner).flatMap { categories =>
      for {
        _ <- check(
               !categories.exists(category =>
                 category.kind == createCategoryRequest.kind && category.name == createCategoryRequest.name
               ),
               BudgetError
                 .Invalid(
                   s"a ${createCategoryRequest.kind.key} category named ${createCategoryRequest.name} exists"
                 )
             )
        _ <- ZIO.foreachDiscard(createCategoryRequest.parentId) { pid =>
               found(categories.find(_.id == pid), BudgetError.CategoryNotFound(pid)).flatMap(p =>
                 check(
                   p.kind == createCategoryRequest.kind && p.parentId.isEmpty,
                   BudgetError.Invalid("a parent must be a top-level category of the same kind")
                 )
               )
             }
        _ <- ZIO.foreachDiscard(
               createCategoryRequest.parentId.flatMap(pid => categories.find(_.id == pid))
             )(p => ZIO.fromEither(TransactionDrafts.usable(p)))
        ownTags <- catalog.tags(owner)
        tagIds   = createCategoryRequest.defaultTags.getOrElse(Nil).distinct
        _       <- checkTagCount(tagIds)
        _       <- ZIO.foreachDiscard(tagIds)(t =>
               check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
             )
        _ <- check(
               createCategoryRequest.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")),
               BudgetError.Invalid("colour must look like #1E88E5")
             )
        id       <- newId
        category <- catalog.createCategory(
                      Category(
                        CategoryId.assume(id),
                        owner,
                        createCategoryRequest.name,
                        createCategoryRequest.kind,
                        createCategoryRequest.parentId,
                        createCategoryRequest.colour,
                        archived = false,
                        tagIds
                      )
                    )
      } yield category
    }

  def setCategoryArchived(
      owner: Subject,
      categoryId: CategoryId,
      archived: Boolean
  ): UIO[Option[Category]] =
    catalog.setCategoryArchived(owner, categoryId, archived)

  def setDefaultTags(
      owner: Subject,
      categoryId: CategoryId,
      tagIds: List[TagId],
      apply: Boolean
  ): IO[BudgetError, DefaultTags] =
    for {
      _       <- checkTagCount(tagIds.distinct)
      ownTags <- catalog.tags(owner)
      _       <-
        ZIO.foreachDiscard(tagIds)(t =>
          check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
        )
      (category, updatedCount) <- catalog
                                    .setDefaultTags(owner, categoryId, tagIds.distinct, apply)
                                    .someOrFail(BudgetError.CategoryNotFound(categoryId))
    } yield DefaultTags(category, updatedCount)

  private def checkTagCount(tagIds: List[TagId]): IO[BudgetError, Unit] = check(
    tagIds.sizeIs <= Tag.MaxPerItem,
    BudgetError.Invalid(s"a category has at most ${Tag.MaxPerItem} default tags")
  )

  def payees(owner: Subject): UIO[List[Payee]] = catalog.payees(owner)

  def createPayee(owner: Subject, createPayeeRequest: CreatePayeeRequest): IO[BudgetError, Payee] =
    catalog.payees(owner).zip(catalog.categories(owner)).flatMap { (payees, categories) =>
      for {
        _ <- check(
               !payees.exists(_.name == createPayeeRequest.name),
               BudgetError.Invalid(s"payee ${createPayeeRequest.name} exists")
             )
        _ <- ZIO.foreachDiscard(createPayeeRequest.defaultCategoryId)(id =>
               found(categories.find(_.id == id), BudgetError.CategoryNotFound(id))
                 .flatMap(c => ZIO.fromEither(TransactionDrafts.usable(c)))
             )
        _ <- check(
               createPayeeRequest.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
               BudgetError.Invalid("aliases must be 1-200 characters")
             )
        id    <- newId
        payee <- catalog.createPayee(
                   Payee(
                     PayeeId.assume(id),
                     owner,
                     createPayeeRequest.name,
                     createPayeeRequest.aliases.getOrElse(Nil).distinct,
                     createPayeeRequest.defaultCategoryId
                   )
                 )
      } yield payee
    }

  def tags(owner: Subject): UIO[List[Tag]] = catalog.tags(owner)

  def createTag(owner: Subject, name: Title): UIO[Tag] =
    catalog
      .tags(owner)
      .flatMap(tags =>
        tags
          .find(_.name == name)
          .fold(newId.flatMap(id => catalog.createTag(Tag(TagId.assume(id), owner, name))))(
            ZIO.succeed(_)
          )
      )

  def setTagTarget(owner: Subject, tagId: TagId, pct: Option[BigDecimal]): IO[BudgetError, Tag] =
    check(
      !pct.exists(p => p <= 0 || p > 100 || p.scale > 2),
      BudgetError.Invalid("a target is a percentage above 0, at most 100, with up to 2 decimals")
    ) *> catalog.setTagTarget(owner, tagId, pct).someOrFail(BudgetError.TagNotFound(tagId))

  def addRates(fxQuotes: List[FxQuote]): IO[BudgetError, Int] =
    check(
      !fxQuotes.exists(r => r.from == r.to || r.rate <= 0),
      BudgetError.Invalid("rates need two currencies and a positive rate")
    ) *>
      catalog.upsertRates(fxQuotes).as(fxQuotes.size)

}
