package moneystack.http.request.portfolio

import zio.json.*

import moneystack.model.portfolio.*
import io.github.iltotore.iron.zioJson.given

given JsonDecoder[BalanceSnapshot] = DeriveJsonDecoder.gen[BalanceSnapshot]

given JsonDecoder[NewPriceAlert] = DeriveJsonDecoder.gen[NewPriceAlert]

given JsonDecoder[Quote] = DeriveJsonDecoder.gen[Quote]

given JsonDecoder[GoalFunding] = DeriveJsonDecoder.gen[GoalFunding]

given JsonDecoder[AltValuation] = DeriveJsonDecoder.gen[AltValuation]

given JsonDecoder[LiabilityStatement] = DeriveJsonDecoder.gen[LiabilityStatement]

given JsonDecoder[NewInvestmentAccount] =
  DeriveJsonDecoder.gen[NewInvestmentAccount]

given JsonDecoder[NewAsset] = DeriveJsonDecoder.gen[NewAsset]

given JsonDecoder[NewPriceSource] =
  DeriveJsonDecoder.gen[NewPriceSource]

given JsonDecoder[ClosePrice] = DeriveJsonDecoder.gen[ClosePrice]

given JsonDecoder[NewActivity] = DeriveJsonDecoder.gen[NewActivity]

given JsonDecoder[NewLimit] = DeriveJsonDecoder.gen[NewLimit]

given JsonDecoder[NewGoal] = DeriveJsonDecoder.gen[NewGoal]

given JsonDecoder[SaveUpInput] = DeriveJsonDecoder.gen[SaveUpInput]

given JsonDecoder[NewAltAsset] = DeriveJsonDecoder.gen[NewAltAsset]

given JsonDecoder[NewLiability] = DeriveJsonDecoder.gen[NewLiability]

given JsonDecoder[NewLoanPayment] = DeriveJsonDecoder.gen[NewLoanPayment]

given JsonDecoder[NewVenturePlatform] =
  DeriveJsonDecoder.gen[NewVenturePlatform]

given JsonDecoder[NewVentureDeal] = DeriveJsonDecoder.gen[NewVentureDeal]

given JsonDecoder[NewVentureEvent] = DeriveJsonDecoder.gen[NewVentureEvent]

given JsonDecoder[BalanceBody] = DeriveJsonDecoder.gen[BalanceBody]

given JsonDecoder[CategoryWeight] = DeriveJsonDecoder.gen[CategoryWeight]

given JsonDecoder[ValuationBody] = DeriveJsonDecoder.gen[ValuationBody]

given JsonDecoder[StatementBody] = DeriveJsonDecoder.gen[StatementBody]

given JsonDecoder[FireBody] = DeriveJsonDecoder.gen[FireBody]
