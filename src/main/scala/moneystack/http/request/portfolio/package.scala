package moneystack.http.request.portfolio

import zio.json.*

import moneystack.http.request.RequestDecoder
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.portfolio.*
import moneystack.model.JsonCodecs
import moneystack.model.JsonCodecs.{decimal, keyed}
import io.github.iltotore.iron.zioJson.given

given JsonDecoder[BalanceSnapshot] = DeriveJsonDecoder.gen[BalanceSnapshot]

given RequestDecoder[NewPriceAlert] = RequestDecoder.derived[NewPriceAlert]

given JsonDecoder[Quote] = DeriveJsonDecoder.gen[Quote]

given JsonDecoder[GoalFunding] = DeriveJsonDecoder.gen[GoalFunding]

given JsonDecoder[AltValuation] = DeriveJsonDecoder.gen[AltValuation]

given JsonDecoder[LiabilityStatement] = DeriveJsonDecoder.gen[LiabilityStatement]

given RequestDecoder[NewInvestmentAccount] = RequestDecoder.derived[NewInvestmentAccount]

given RequestDecoder[NewAsset] = RequestDecoder.derived[NewAsset]

given RequestDecoder[NewPriceSource] = RequestDecoder.derived[NewPriceSource]

given JsonDecoder[ClosePrice] = DeriveJsonDecoder.gen[ClosePrice]

given RequestDecoder[NewActivity] = RequestDecoder.derived[NewActivity]

given RequestDecoder[NewLimit] = RequestDecoder.derived[NewLimit]

given RequestDecoder[NewGoal] = RequestDecoder.derived[NewGoal]

given RequestDecoder[SaveUpInput] = RequestDecoder.derived[SaveUpInput]

given RequestDecoder[NewAltAsset] = RequestDecoder.derived[NewAltAsset]

given RequestDecoder[NewLiability] = RequestDecoder.derived[NewLiability]

given RequestDecoder[NewLoanPayment] = RequestDecoder.derived[NewLoanPayment]

given RequestDecoder[NewVenturePlatform] = RequestDecoder.derived[NewVenturePlatform]

given RequestDecoder[NewVentureDeal] = RequestDecoder.derived[NewVentureDeal]

given RequestDecoder[NewVentureEvent] = RequestDecoder.derived[NewVentureEvent]

given RequestDecoder[BalanceBody] = RequestDecoder.derived[BalanceBody]

given JsonDecoder[CategoryWeight] = DeriveJsonDecoder.gen[CategoryWeight]

given RequestDecoder[ValuationBody] = RequestDecoder.derived[ValuationBody]

given RequestDecoder[StatementBody] = RequestDecoder.derived[StatementBody]

given RequestDecoder[FireBody] = RequestDecoder.derived[FireBody]

given categoryWeightRows: RequestDecoder[List[CategoryWeight]] =
  RequestDecoder.direct(JsonCodecs.decoder[List[CategoryWeight]])

given quoteRows: RequestDecoder[List[Quote]] =
  RequestDecoder.direct(JsonCodecs.decoder[List[Quote]])

given closePriceRows: RequestDecoder[List[ClosePrice]] =
  RequestDecoder.direct(JsonCodecs.decoder[List[ClosePrice]])
