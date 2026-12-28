package moneystack.service.portfolio

import java.time.LocalDate

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{InvestmentAccountRepository, PlanRepository}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Savings goals funded by account shares, save-up projections and FIRE planning.
  */
final class PlanningService(
    portfolio: PortfolioService,
    accounts: InvestmentAccountRepository,
    plans: PlanRepository
) {

  import PlanningService.*

  def createGoal(owner: Subject, request: NewGoal): IO[PortfolioError, Goal] =
    for {
      _ <- check(
             isPositiveAmount(request.targetAmount),
             PortfolioError.InvalidInput("the target must be positive")
           )
      _ <- check(
             request.monthlyContribution.forall(_ >= 0),
             PortfolioError.InvalidInput("the monthly contribution must not be negative")
           )
      _ <- check(
             validReturn(request.expectedAnnualReturn),
             PortfolioError.InvalidInput("expected return must be between -20% and 50%")
           )
      _ <-
        check(
          request.funding.map(_.accountId).distinct.size == request.funding.size,
          PortfolioError.InvalidInput("each account may fund a goal once")
        )
      owned <- accounts.list(owner)
      _     <- ZIO.foreachDiscard(request.funding)(f =>
             found(owned.find(_.id == f.accountId), PortfolioError.AccountNotFound(f.accountId))
           )
      id   <- uuid
      now  <- Clock.instant
      goal <- plans.createGoal(
                Goal(
                  GoalId.assume(id),
                  owner,
                  request.name,
                  request.targetAmount,
                  request.currency,
                  request.targetDate,
                  request.monthlyContribution.getOrElse(BigDecimal(0)),
                  request.expectedAnnualReturn.getOrElse(BigDecimal(0)),
                  request.funding,
                  now
                )
              )
    } yield goal

  def deleteGoal(owner: Subject, id: GoalId): IO[PortfolioError, Unit] =
    plans.deleteGoal(owner, id).flatMap(deleted => check(deleted, PortfolioError.GoalNotFound(id)))

  /**
    * Each goal's funded value on `asOf` and its projection. Goals in the same currency share one
    * valuation.
    */
  def goals(owner: Subject, asOf: LocalDate): IO[PortfolioError, List[GoalProgress]] =
    for {
      saved  <- plans.goals(owner)
      values <- ZIO
                  .foreach(saved.map(_.currency).distinct)(ccy =>
                    portfolio.accountValues(owner, asOf, ccy).map(ccy -> _)
                  )
                  .map(_.toMap)
    } yield saved.map { goal =>
      val byAccount = values(goal.currency)
      val current   = goal.funding
        .map(f => byAccount.getOrElse(f.accountId, BigDecimal(0)) * f.shareBps.value / 10_000)
        .sum
        .setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
      GoalProgress(
        goal,
        current,
        SaveUp.overview(
          SaveUpInput(
            current,
            goal.targetAmount,
            goal.targetDate,
            goal.monthlyContribution,
            goal.expectedAnnualReturn
          ),
          asOf
        )
      )
    }

  def saveUp(saveUpInput: SaveUpInput, asOf: LocalDate): Either[PortfolioError, SaveUpOverview] =
    for {
      _ <- Either.cond(
             saveUpInput.targetAmount > 0 && saveUpInput.currentValue >= 0 && saveUpInput.monthlyContribution >= 0,
             (),
             PortfolioError.InvalidInput(
               "amounts must not be negative and the target must be positive"
             )
           )
      _ <- Either.cond(
             validReturn(Some(saveUpInput.expectedAnnualReturn)),
             (),
             PortfolioError.InvalidInput("expected return must be between -20% and 50%")
           )
    } yield SaveUp.overview(saveUpInput, asOf)

  def fire(fireInput: FireInput): Either[PortfolioError, FireResult] =
    Fire.validate(fireInput).map(_ => Fire.run(fireInput))

  private def validReturn(r: Option[BigDecimal]): Boolean = r.forall(r => r >= -0.2 && r <= 0.5)

}

object PlanningService {

  export moneystack.model.portfolio.PlanningApi.*

  val layer
      : URLayer[PortfolioService & InvestmentAccountRepository & PlanRepository, PlanningService] =
    ZLayer.derive[PlanningService]

}
