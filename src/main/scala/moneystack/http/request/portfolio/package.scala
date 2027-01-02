package moneystack.http.request.portfolio

import zio.json.*

import moneystack.http.request.RequestDecoder
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.portfolio.*
import moneystack.model.JsonCodecs
import moneystack.model.JsonCodecs.{decimal, keyed}
import io.github.iltotore.iron.zioJson.given

given JsonDecoder[BalanceSnapshot] = DeriveJsonDecoder.gen[BalanceSnapshot]

given RequestDecoder[CreatePriceAlertRequest] = RequestDecoder.derived[CreatePriceAlertRequest]

given JsonDecoder[Quote] = DeriveJsonDecoder.gen[Quote]

given JsonDecoder[GoalFunding] = DeriveJsonDecoder.gen[GoalFunding]

given JsonDecoder[AltValuation] = DeriveJsonDecoder.gen[AltValuation]

given JsonDecoder[LiabilityStatement] = DeriveJsonDecoder.gen[LiabilityStatement]

given RequestDecoder[CreateInvestmentAccountRequest] =
  RequestDecoder.derived[CreateInvestmentAccountRequest]

given RequestDecoder[CreateAssetRequest] = RequestDecoder.derived[CreateAssetRequest]

given RequestDecoder[SetPriceSourceRequest] = RequestDecoder.derived[SetPriceSourceRequest]

given JsonDecoder[ClosePrice] = DeriveJsonDecoder.gen[ClosePrice]

given RequestDecoder[SaveActivityRequest] = RequestDecoder.derived[SaveActivityRequest]

given RequestDecoder[CreateLimitRequest] = RequestDecoder.derived[CreateLimitRequest]

given RequestDecoder[CreateGoalRequest] = RequestDecoder.derived[CreateGoalRequest]

given RequestDecoder[CalculateSaveUpRequest] = RequestDecoder.derived[CalculateSaveUpRequest]

given RequestDecoder[CreateAltAssetRequest] = RequestDecoder.derived[CreateAltAssetRequest]

given RequestDecoder[CreateLiabilityRequest] = RequestDecoder.derived[CreateLiabilityRequest]

given RequestDecoder[CreateLoanPaymentRequest] = RequestDecoder.derived[CreateLoanPaymentRequest]

given RequestDecoder[CreateVenturePlatformRequest] =
  RequestDecoder.derived[CreateVenturePlatformRequest]

given RequestDecoder[CreateVentureDealRequest] = RequestDecoder.derived[CreateVentureDealRequest]

given RequestDecoder[CreateVentureEventRequest] = RequestDecoder.derived[CreateVentureEventRequest]

given RequestDecoder[RecordAccountBalanceRequest] =
  RequestDecoder.derived[RecordAccountBalanceRequest]

given JsonDecoder[CategoryWeight] = DeriveJsonDecoder.gen[CategoryWeight]

given RequestDecoder[AddAssetValuationRequest] = RequestDecoder.derived[AddAssetValuationRequest]

given RequestDecoder[AddLiabilityStatementRequest] =
  RequestDecoder.derived[AddLiabilityStatementRequest]

given RequestDecoder[SimulateFireRequest] = RequestDecoder.derived[SimulateFireRequest]

given categoryWeightRows: RequestDecoder[SetCategoryWeightsRequest] =
  RequestDecoder
    .direct(JsonCodecs.decoder[List[CategoryWeight]])
    .map(SetCategoryWeightsRequest.apply)

given quoteRows: RequestDecoder[ImportQuotesRequest] =
  RequestDecoder.direct(JsonCodecs.decoder[List[Quote]]).map(ImportQuotesRequest.apply)

given closePriceRows: RequestDecoder[ImportClosePricesRequest] =
  RequestDecoder.direct(JsonCodecs.decoder[List[ClosePrice]]).map(ImportClosePricesRequest.apply)
