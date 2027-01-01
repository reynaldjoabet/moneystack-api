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

given RequestDecoder[NewBudgetAccount] = RequestDecoder.derived[NewBudgetAccount]

given RequestDecoder[NewCategory] = RequestDecoder.derived[NewCategory]

given RequestDecoder[NewPayee] = RequestDecoder.derived[NewPayee]

given RequestDecoder[NewTransaction] = RequestDecoder.derived[NewTransaction]

given RequestDecoder[NewRule] = {
  import RuleJson.Codecs.given
  RequestDecoder.derived[NewRule]
}

given RequestDecoder[NewBudget] = RequestDecoder.derived[NewBudget]

given RequestDecoder[NewRecurringTransaction] = RequestDecoder.derived[NewRecurringTransaction]

given RequestDecoder[NewRejectedRecurringTransaction] =
  RequestDecoder.derived[NewRejectedRecurringTransaction]

given RequestDecoder[NewObjective] = RequestDecoder.derived[NewObjective]

given RequestDecoder[ExcludeFromStatsBody] = RequestDecoder.derived[ExcludeFromStatsBody]

given RequestDecoder[DefaultTagsBody] = RequestDecoder.derived[DefaultTagsBody]

given RequestDecoder[ReviewedBody] = RequestDecoder.derived[ReviewedBody]

given RequestDecoder[ToTransfersBody] = RequestDecoder.derived[ToTransfersBody]

given RequestDecoder[TransferPairsBody] = RequestDecoder.derived[TransferPairsBody]

given RequestDecoder[NextDateBody] = RequestDecoder.derived[NextDateBody]

given RequestDecoder[PeriodNoteBody] = RequestDecoder.derived[PeriodNoteBody]

given RequestDecoder[RolloverResetBody] = RequestDecoder.derived[RolloverResetBody]

given RequestDecoder[ArchiveBody] = RequestDecoder.derived[ArchiveBody]

given RequestDecoder[ShareBody] = RequestDecoder.derived[ShareBody]

given RequestDecoder[NewTransactionTemplate] = RequestDecoder.derived[NewTransactionTemplate]

given RequestDecoder[TemplateUse] = RequestDecoder.derived[TemplateUse]

given RequestDecoder[MergeCategoryBody] = RequestDecoder.derived[MergeCategoryBody]

given RequestDecoder[MergePayeeBody] = RequestDecoder.derived[MergePayeeBody]

given RequestDecoder[MergeTagBody] = RequestDecoder.derived[MergeTagBody]

given RequestDecoder[MergeBudgetAccountBody] = RequestDecoder.derived[MergeBudgetAccountBody]

given RequestDecoder[TagBody] = RequestDecoder.derived[TagBody]

given RequestDecoder[TagTargetBody] = RequestDecoder.derived[TagTargetBody]

given RequestDecoder[PayBody] = RequestDecoder.derived[PayBody]

given RequestDecoder[BankAccountLink] = RequestDecoder.derived[BankAccountLink]

given RequestDecoder[BankTokens] =
  RequestDecoder
    .derived[BankTokensBody]
    .mapOrFail(body => BankTokens.either(body.token, body.appToken))

given RequestDecoder[NewBankConnection] =
  RequestDecoder
    .derived[NewBankConnectionBody]
    .mapOrFail(body =>
      BankTokens
        .either(body.token, body.appToken)
        .filterOrElse(
          tokens => tokens.appToken.isDefined == (body.provider == BankProvider.Akahu),
          "akahu needs an appToken, and the others have none"
        )
        .map(NewBankConnection(body.provider, body.name, _))
    )
