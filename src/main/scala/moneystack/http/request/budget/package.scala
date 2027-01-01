package moneystack.http.request.budget

import zio.json.*

import moneystack.http.request.RequestDecoder
import io.github.iltotore.iron.jsoniter.given
import moneystack.client.banks.BankTokens
import moneystack.model.budget.*
import moneystack.model.budget.RuleJson.given
import moneystack.model.budget.SplitJson.given
import moneystack.model.JsonCodecs.{decimal, keyed}
import io.github.iltotore.iron.zioJson.given

given JsonDecoder[TransferPair] = DeriveJsonDecoder.gen[TransferPair]

given JsonDecoder[CategoryLimit] = DeriveJsonDecoder.gen[CategoryLimit]

given RequestDecoder[CreateBudgetAccountRequest] =
  RequestDecoder.derived[CreateBudgetAccountRequest]

given RequestDecoder[CreateCategoryRequest] = RequestDecoder.derived[CreateCategoryRequest]

given RequestDecoder[CreatePayeeRequest] = RequestDecoder.derived[CreatePayeeRequest]

given RequestDecoder[SaveTransactionRequest] = RequestDecoder.derived[SaveTransactionRequest]

given RequestDecoder[CreateRuleRequest] = {
  import RuleJson.Codecs.given
  RequestDecoder.derived[CreateRuleRequest]
}

given RequestDecoder[CreateBudgetRequest] = RequestDecoder.derived[CreateBudgetRequest]

given RequestDecoder[CreateRecurringTransactionRequest] =
  RequestDecoder.derived[CreateRecurringTransactionRequest]

given RequestDecoder[CreateRejectedRecurringTransactionRequest] =
  RequestDecoder.derived[CreateRejectedRecurringTransactionRequest]

given RequestDecoder[CreateObjectiveRequest] = RequestDecoder.derived[CreateObjectiveRequest]

given RequestDecoder[SetTransactionStatsExclusionRequest] =
  RequestDecoder.derived[SetTransactionStatsExclusionRequest]

given RequestDecoder[SetCategoryDefaultTagsRequest] =
  RequestDecoder.derived[SetCategoryDefaultTagsRequest]

given RequestDecoder[MarkTransactionsReviewedRequest] =
  RequestDecoder.derived[MarkTransactionsReviewedRequest]

given RequestDecoder[ConvertToTransfersRequest] = RequestDecoder.derived[ConvertToTransfersRequest]

given RequestDecoder[ReviewTransferPairsRequest] =
  RequestDecoder.derived[ReviewTransferPairsRequest]

given RequestDecoder[SetNextTransactionDateRequest] =
  RequestDecoder.derived[SetNextTransactionDateRequest]

given RequestDecoder[SetBudgetPeriodNoteRequest] =
  RequestDecoder.derived[SetBudgetPeriodNoteRequest]

given RequestDecoder[SetRolloverResetRequest] = RequestDecoder.derived[SetRolloverResetRequest]

given RequestDecoder[SetArchivedRequest] = RequestDecoder.derived[SetArchivedRequest]

given RequestDecoder[ShareBudgetAccountRequest] = RequestDecoder.derived[ShareBudgetAccountRequest]

given RequestDecoder[CreateTransactionTemplateRequest] =
  RequestDecoder.derived[CreateTransactionTemplateRequest]

given RequestDecoder[UseTemplateRequest] = RequestDecoder.derived[UseTemplateRequest]

given RequestDecoder[MergeCategoryRequest] = RequestDecoder.derived[MergeCategoryRequest]

given RequestDecoder[MergePayeeRequest] = RequestDecoder.derived[MergePayeeRequest]

given RequestDecoder[MergeTagRequest] = RequestDecoder.derived[MergeTagRequest]

given RequestDecoder[MergeBudgetAccountRequest] = RequestDecoder.derived[MergeBudgetAccountRequest]

given RequestDecoder[CreateTagRequest] = RequestDecoder.derived[CreateTagRequest]

given RequestDecoder[SetTagTargetRequest] = RequestDecoder.derived[SetTagTargetRequest]

given RequestDecoder[PayRecurringTransactionRequest] =
  RequestDecoder.derived[PayRecurringTransactionRequest]

given RequestDecoder[LinkBankAccountRequest] = RequestDecoder.derived[LinkBankAccountRequest]

given RequestDecoder[BankTokens] =
  RequestDecoder
    .derived[ReplaceBankTokensRequest]
    .mapOrFail(body => BankTokens.either(body.token, body.appToken))

given RequestDecoder[NewBankConnection] =
  RequestDecoder
    .derived[CreateBankConnectionRequest]
    .mapOrFail(body =>
      BankTokens
        .either(body.token, body.appToken)
        .filterOrElse(
          tokens => tokens.appToken.isDefined == (body.provider == BankProvider.Akahu),
          "akahu needs an appToken, and the others have none"
        )
        .map(NewBankConnection(body.provider, body.name, _))
    )
