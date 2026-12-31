package moneystack.http.routes.budget

import java.util.UUID

import zio.{Tag as _, *}
import zio.http.*

import moneystack.http.request.budget.{given, *}
import moneystack.http.request.QueryReader
import moneystack.http.response.budget.{DefaultTags, given}
import moneystack.http.JsonBody
import moneystack.model.budget.*
import moneystack.model.money.FxQuote
import moneystack.service.budget.{MergeService, MoneyService, TransactionTemplateService}
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * Budget accounts, household sharing, categories/payees/tags, merges, templates, and shared FX
  * rates.
  */
private[budget] final class BudgetAccountRoutes(
    helpers: BudgetRouteHelpers,
    money: MoneyService,
    merges: MergeService,
    templates: TransactionTemplateService
) {

  import helpers.support.*

  private val budgetAccounts = Routes(
    Method.GET / "budget" / "accounts" -> handler((_: Request) =>
      respond(user => money.budgetAccounts(user))
    ),
    Method.POST / "budget" / "accounts" -> handler((req: Request) =>
      withBody[NewBudgetAccount, BudgetAccount](req, Status.Created)((user, newBudgetAccount) =>
        money.createBudgetAccount(user, newBudgetAccount)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ArchiveBody](req)
            .flatMap(archiveBody =>
              money
                .setBudgetAccountArchived(user, BudgetAccountId.assume(id), archiveBody.archived)
                .map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "shares" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ShareBody](req)
            .flatMap(shareBody =>
              money
                .shareBudgetAccount(user, BudgetAccountId.assume(id), shareBody.userId)
                .mapBoth(errorResponse, _ => Response.status(Status.NoContent))
            )
        )
    ),
    Method.DELETE / "budget" / "accounts" / uuid("id") / "shares" / string("member") ->
      handler((id: UUID, member: String, _: Request) =>
        QueryReader
          .orBadRequest(Subject.either(member))
          .flatMap(other =>
            noContent(user => money.unshareBudgetAccount(user, BudgetAccountId.assume(id), other))
          )
      ),
    Method.GET / "budget" / "invitations" -> handler((_: Request) =>
      respond(user => money.invitations(user))
    ),
    // To decline, or to leave later: DELETE /budget/accounts/{id}/shares/{own user id}
    Method.POST / "budget" / "invitations" / uuid("id") / "accept" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => money.acceptInvitation(user, BudgetAccountId.assume(id)))
    )
  )

  private val catalogue = Routes(
    Method.GET / "budget" / "categories" -> handler((_: Request) =>
      respond(user => money.categories(user))
    ),
    Method.POST / "budget" / "categories" -> handler((req: Request) =>
      withBody[NewCategory, Category](req, Status.Created)((user, newCategory) =>
        money.createCategory(user, newCategory)
      )
    ),
    Method.POST / "budget" / "categories" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ArchiveBody](req)
            .flatMap(archiveBody =>
              money
                .setCategoryArchived(user, CategoryId.assume(id), archiveBody.archived)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "budget" / "categories" / uuid("id") / "default-tags" -> handler(
      (id: UUID, req: Request) =>
        withBody[DefaultTagsBody, DefaultTags](req)((user, defaultTagsBody) =>
          money.setDefaultTags(
            user,
            CategoryId.assume(id),
            defaultTagsBody.tags,
            defaultTagsBody.applyToExisting.getOrElse(false)
          )
        )
    ),
    Method.GET / "budget" / "payees" -> handler((_: Request) =>
      respond(user => money.payees(user))
    ),
    Method.POST / "budget" / "payees" -> handler((req: Request) =>
      withBody[NewPayee, Payee](req, Status.Created)((user, newPayee) =>
        money.createPayee(user, newPayee)
      )
    ),
    Method.GET / "budget" / "tags"  -> handler((_: Request) => respond(user => money.tags(user))),
    Method.POST / "budget" / "tags" -> handler((req: Request) =>
      withBody[TagBody, Tag](req, Status.Created)((user, tagBody) =>
        money.createTag(user, tagBody.name)
      )
    ),
    Method.PUT / "budget" / "tags" / uuid("id") / "target" -> handler((id: UUID, req: Request) =>
      withBody[TagTargetBody, Tag](req)((user, tagTargetBody) =>
        money.setTagTarget(user, TagId.assume(id), tagTargetBody.targetPct)
      )
    )
  )

  private val merging = Routes(
    Method.POST / "budget" / "categories" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withBody[MergeCategoryBody, MergeReport](req)((user, mergeBody) =>
          merges.mergeCategories(user, CategoryId.assume(id), mergeBody.into)
        )
    ),
    Method.POST / "budget" / "payees" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withBody[MergePayeeBody, MergeReport](req)((user, mergeBody) =>
        merges.mergePayees(user, PayeeId.assume(id), mergeBody.into)
      )
    ),
    Method.POST / "budget" / "tags" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withBody[MergeTagBody, MergeReport](req)((user, mergeBody) =>
        merges.mergeTags(user, TagId.assume(id), mergeBody.into)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withBody[MergeBudgetAccountBody, MergeReport](req)((user, mergeBody) =>
          merges.mergeBudgetAccounts(
            user,
            BudgetAccountId.assume(id),
            mergeBody.into,
            mergeBody.deleteTransfersBetween.getOrElse(false)
          )
        )
    )
  )

  private val transactionTemplates = Routes(
    Method.GET / "budget" / "templates" -> handler((_: Request) =>
      respond(user => templates.list(user))
    ),
    Method.POST / "budget" / "templates" -> handler((req: Request) =>
      withBody[NewTransactionTemplate, TransactionTemplate](req, Status.Created)(
        (user, newTransactionTemplate) => templates.create(user, newTransactionTemplate)
      )
    ),
    Method.DELETE / "budget" / "templates" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => templates.delete(user, TransactionTemplateId.assume(id)))
    ),
    Method.POST / "budget" / "templates" / uuid("id") / "use" -> handler((id: UUID, req: Request) =>
      withBody[TemplateUse, Transaction](req, Status.Created)((user, templateUse) =>
        QueryReader.today.flatMap(
          templates.use(user, TransactionTemplateId.assume(id), templateUse, _)
        )
      )
    )
  )

  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.PUT / "budget" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxQuote], Map[String, Int]](req)((_, fxQuotes) =>
        money.addRates(fxQuotes).map(n => Map("saved" -> n))
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    budgetAccounts ++ catalogue ++ merging ++ transactionTemplates

}
