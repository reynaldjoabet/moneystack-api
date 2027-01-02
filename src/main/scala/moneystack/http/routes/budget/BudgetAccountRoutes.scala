package moneystack.http.routes.budget

import java.util.UUID

import zio.{Tag as _, *}
import zio.http.*

import moneystack.http.request.budget.{given, *}
import moneystack.http.request.ImportFxRatesRequest
import moneystack.http.request.JsonBodyReader
import moneystack.http.request.QueryReader
import moneystack.http.response.budget.given
import moneystack.model.budget.*
import moneystack.service.budget.{MergeService, MoneyService, TransactionTemplateService}
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * Budget accounts, household sharing, categories/payees/tags, merges, templates, and shared FX
  * rates.
  */
private[budget] final class BudgetAccountRoutes(
    money: MoneyService,
    merges: MergeService,
    templates: TransactionTemplateService
) {

  import budgetHandlerSupport.*

  private val budgetAccounts = Routes(
    Method.GET / "budget" / "accounts" -> handler((_: Request) =>
      respond(user => money.budgetAccounts(user))
    ),
    Method.POST / "budget" / "accounts" -> handler((req: Request) =>
      withJsonBody[CreateBudgetAccountRequest, BudgetAccount](req, Status.Created)(
        (user, createBudgetAccountRequest) =>
          money.createBudgetAccount(user, createBudgetAccountRequest.toNewBudgetAccount)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetArchivedRequest](req)
            .flatMap(setArchivedRequest =>
              money
                .setBudgetAccountArchived(
                  user,
                  BudgetAccountId.assume(id),
                  setArchivedRequest.archived
                )
                .map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "shares" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[ShareBudgetAccountRequest](req)
            .flatMap(shareBudgetAccountRequest =>
              money
                .shareBudgetAccount(
                  user,
                  BudgetAccountId.assume(id),
                  shareBudgetAccountRequest.userId
                )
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
      withJsonBody[CreateCategoryRequest, Category](req, Status.Created)(
        (user, createCategoryRequest) =>
          money.createCategory(user, createCategoryRequest.toNewCategory)
      )
    ),
    Method.POST / "budget" / "categories" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetArchivedRequest](req)
            .flatMap(setArchivedRequest =>
              money
                .setCategoryArchived(user, CategoryId.assume(id), setArchivedRequest.archived)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "budget" / "categories" / uuid("id") / "default-tags" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SetCategoryDefaultTagsRequest, DefaultTags](req)(
          (user, setCategoryDefaultTagsRequest) =>
            money.setDefaultTags(
              user,
              CategoryId.assume(id),
              setCategoryDefaultTagsRequest.tags,
              setCategoryDefaultTagsRequest.applyToExisting.getOrElse(false)
            )
        )
    ),
    Method.GET / "budget" / "payees" -> handler((_: Request) =>
      respond(user => money.payees(user))
    ),
    Method.POST / "budget" / "payees" -> handler((req: Request) =>
      withJsonBody[CreatePayeeRequest, Payee](req, Status.Created)((user, createPayeeRequest) =>
        money.createPayee(user, createPayeeRequest.toNewPayee)
      )
    ),
    Method.GET / "budget" / "tags"  -> handler((_: Request) => respond(user => money.tags(user))),
    Method.POST / "budget" / "tags" -> handler((req: Request) =>
      withJsonBody[CreateTagRequest, Tag](req, Status.Created)((user, createTagRequest) =>
        money.createTag(user, createTagRequest.name)
      )
    ),
    Method.PUT / "budget" / "tags" / uuid("id") / "target" -> handler((id: UUID, req: Request) =>
      withJsonBody[SetTagTargetRequest, Tag](req)((user, setTagTargetRequest) =>
        money.setTagTarget(user, TagId.assume(id), setTagTargetRequest.targetPct)
      )
    )
  )

  private val merging = Routes(
    Method.POST / "budget" / "categories" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[MergeCategoryRequest, MergeReport](req)((user, mergeCategoryRequest) =>
          merges.mergeCategories(user, CategoryId.assume(id), mergeCategoryRequest.into)
        )
    ),
    Method.POST / "budget" / "payees" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withJsonBody[MergePayeeRequest, MergeReport](req)((user, mergePayeeRequest) =>
        merges.mergePayees(user, PayeeId.assume(id), mergePayeeRequest.into)
      )
    ),
    Method.POST / "budget" / "tags" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withJsonBody[MergeTagRequest, MergeReport](req)((user, mergeTagRequest) =>
        merges.mergeTags(user, TagId.assume(id), mergeTagRequest.into)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[MergeBudgetAccountRequest, MergeReport](req)(
          (user, mergeBudgetAccountRequest) =>
            merges.mergeBudgetAccounts(
              user,
              BudgetAccountId.assume(id),
              mergeBudgetAccountRequest.into,
              mergeBudgetAccountRequest.deleteTransfersBetween.getOrElse(false)
            )
        )
    )
  )

  private val transactionTemplates = Routes(
    Method.GET / "budget" / "templates" -> handler((_: Request) =>
      respond(user => templates.list(user))
    ),
    Method.POST / "budget" / "templates" -> handler((req: Request) =>
      withJsonBody[CreateTransactionTemplateRequest, TransactionTemplate](req, Status.Created)(
        (user, createTransactionTemplateRequest) =>
          templates.create(user, createTransactionTemplateRequest.toNewTransactionTemplate)
      )
    ),
    Method.DELETE / "budget" / "templates" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => templates.delete(user, TransactionTemplateId.assume(id)))
    ),
    Method.POST / "budget" / "templates" / uuid("id") / "use" -> handler((id: UUID, req: Request) =>
      withJsonBody[UseTemplateRequest, Transaction](req, Status.Created)(
        (user, useTemplateRequest) =>
          QueryReader.today.flatMap(
            templates.use(
              user,
              TransactionTemplateId.assume(id),
              useTemplateRequest.toTemplateUse,
              _
            )
          )
      )
    )
  )

  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.PUT / "budget" / "fx-rates" -> handler((req: Request) =>
      withJsonBody[ImportFxRatesRequest, Map[String, Int]](req)((_, body) =>
        money.addRates(body.rates).map(n => Map("saved" -> n))
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    budgetAccounts ++ catalogue ++ merging ++ transactionTemplates

}
