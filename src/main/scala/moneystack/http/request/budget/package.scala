package moneystack.http.request.budget

import zio.json.*

import moneystack.client.banks.BankTokens
import moneystack.model.budget.*
import moneystack.model.Title
import io.github.iltotore.iron.zioJson.given
import moneystack.model.budget.RuleJson.given
import moneystack.model.budget.SplitJson.given

given JsonDecoder[TransferPair] = DeriveJsonDecoder.gen[TransferPair]

given JsonDecoder[CategoryLimit] = DeriveJsonDecoder.gen[CategoryLimit]

given JsonDecoder[NewBudgetAccount] = DeriveJsonDecoder.gen[NewBudgetAccount]

given JsonDecoder[NewCategory] = DeriveJsonDecoder.gen[NewCategory]

given JsonDecoder[NewPayee] = DeriveJsonDecoder.gen[NewPayee]

given JsonDecoder[NewTransaction] = DeriveJsonDecoder.gen[NewTransaction]

given JsonDecoder[NewRule] = DeriveJsonDecoder.gen[NewRule]

given JsonDecoder[NewBudget] = DeriveJsonDecoder.gen[NewBudget]

given JsonDecoder[NewRecurringTransaction] =
  DeriveJsonDecoder.gen[NewRecurringTransaction]

given JsonDecoder[NewRejectedRecurringTransaction] =
  DeriveJsonDecoder.gen[NewRejectedRecurringTransaction]

given JsonDecoder[NewObjective] = DeriveJsonDecoder.gen[NewObjective]

given JsonDecoder[ExcludeFromStatsBody] = DeriveJsonDecoder.gen[ExcludeFromStatsBody]

given JsonDecoder[DefaultTagsBody] = DeriveJsonDecoder.gen[DefaultTagsBody]

given JsonDecoder[ReviewedBody] = DeriveJsonDecoder.gen[ReviewedBody]

given JsonDecoder[ToTransfersBody] = DeriveJsonDecoder.gen[ToTransfersBody]

given JsonDecoder[TransferPairsBody] = DeriveJsonDecoder.gen[TransferPairsBody]

given JsonDecoder[NextDateBody] = DeriveJsonDecoder.gen[NextDateBody]

given JsonDecoder[PeriodNoteBody] = DeriveJsonDecoder.gen[PeriodNoteBody]

given JsonDecoder[RolloverResetBody] = DeriveJsonDecoder.gen[RolloverResetBody]

given JsonDecoder[ArchiveBody] = DeriveJsonDecoder.gen[ArchiveBody]

given JsonDecoder[ShareBody] = DeriveJsonDecoder.gen[ShareBody]

given JsonDecoder[NewTransactionTemplate] =
  DeriveJsonDecoder.gen[NewTransactionTemplate]

given JsonDecoder[TemplateUse] = DeriveJsonDecoder.gen[TemplateUse]

given JsonDecoder[MergeCategoryBody] = DeriveJsonDecoder.gen[MergeCategoryBody]

given JsonDecoder[MergePayeeBody] = DeriveJsonDecoder.gen[MergePayeeBody]

given JsonDecoder[MergeTagBody] = DeriveJsonDecoder.gen[MergeTagBody]

given JsonDecoder[MergeBudgetAccountBody] = DeriveJsonDecoder.gen[MergeBudgetAccountBody]

given JsonDecoder[TagBody] = DeriveJsonDecoder.gen[TagBody]

given JsonDecoder[TagTargetBody] = DeriveJsonDecoder.gen[TagTargetBody]

given JsonDecoder[PayBody] = DeriveJsonDecoder.gen[PayBody]

private final case class NewBankConnectionBody(
    provider: BankProvider,
    name: Option[Title],
    token: String,
    appToken: Option[String]
)

private final case class BankTokensBody(token: String, appToken: Option[String])

given JsonDecoder[BankAccountLink] = DeriveJsonDecoder.gen[BankAccountLink]

given JsonDecoder[BankTokens] =
  DeriveJsonDecoder
    .gen[BankTokensBody]
    .mapOrFail(body => BankTokens.either(body.token, body.appToken))

given JsonDecoder[NewBankConnection] =
  DeriveJsonDecoder
    .gen[NewBankConnectionBody]
    .mapOrFail(body =>
      BankTokens
        .either(body.token, body.appToken)
        .filterOrElse(
          tokens => tokens.appToken.isDefined == (body.provider == BankProvider.Akahu),
          "akahu needs an appToken, and the others have none"
        )
        .map(NewBankConnection(body.provider, body.name, _))
    )
