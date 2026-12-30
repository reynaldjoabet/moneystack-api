package moneystack.service.portfolio

import java.time.LocalDate

import zio.*

import moneystack.http.request.portfolio.NewGoal
import moneystack.http.response.portfolio.GoalProgress
import moneystack.model.error.PortfolioError
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{InvestmentAccountRepository, PortfolioPlanRepository}
import resourceserver.model.jose.Subject
import PortfolioChecks.*

/**
  * Savings goals funded by account shares, save-up projections and FIRE planning.
  */
final class GoalService(
    portfolio: PortfolioService,
    accounts: InvestmentAccountRepository,
    portfolioPlanRepository: PortfolioPlanRepository
) {

  def createGoal(owner: Subject, newGoal: NewGoal): IO[PortfolioError, Goal] =
    for {
      _ <- check(
             isPositiveAmount(newGoal.targetAmount),
             PortfolioError.InvalidInput("the target must be positive")
           )
      _ <- check(
             newGoal.monthlyContribution.forall(_ >= 0),
             PortfolioError.InvalidInput("the monthly contribution must not be negative")
           )
      _ <- check(
             validReturn(newGoal.expectedAnnualReturn),
             PortfolioError.InvalidInput("expected return must be between -20% and 50%")
           )
      _ <-
        check(
          newGoal.funding.map(_.accountId).distinct.size == newGoal.funding.size,
          PortfolioError.InvalidInput("each account may fund a goal once")
        )
      ownedInvestmentAccounts <- accounts.list(owner)
      _                       <- ZIO.foreachDiscard(newGoal.funding)(f =>
             found(
               ownedInvestmentAccounts.find(_.id == f.accountId),
               PortfolioError.AccountNotFound(f.accountId)
             )
           )
      id   <- newId
      now  <- Clock.instant
      goal <- portfolioPlanRepository.createGoal(
                Goal(
                  GoalId.assume(id),
                  owner,
                  newGoal.name,
                  newGoal.targetAmount,
                  newGoal.currency,
                  newGoal.targetDate,
                  newGoal.monthlyContribution.getOrElse(BigDecimal(0)),
                  newGoal.expectedAnnualReturn.getOrElse(BigDecimal(0)),
                  newGoal.funding,
                  now
                )
              )
    } yield goal

  def deleteGoal(owner: Subject, goalId: GoalId): IO[PortfolioError, Unit] =
    portfolioPlanRepository
      .deleteGoal(owner, goalId)
      .flatMap(deleted => check(deleted, PortfolioError.GoalNotFound(goalId)))

  /**
    * Each goal's funded value on `asOf` and its projection. Goals in the same currency share one
    * valuation.
    */
  def goals(owner: Subject, asOf: LocalDate): IO[PortfolioError, List[GoalProgress]] =
    for {
      savedGoals <- portfolioPlanRepository.goals(owner)
      values     <- ZIO
                  .foreach(savedGoals.map(_.currency).distinct)(ccy =>
                    portfolio.accountValues(owner, asOf, ccy).map(ccy -> _)
                  )
                  .map(_.toMap)
    } yield savedGoals.map { goal =>
      val byAccount    = values(goal.currency)
      val fundedAmount = goal.funding
        .map(f => byAccount.getOrElse(f.accountId, BigDecimal(0)) * f.shareBps.value / 10_000)
        .sum
        .setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
      GoalProgress(
        goal,
        fundedAmount,
        SaveUp.overview(
          SaveUpInput(
            fundedAmount,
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

object GoalService {

  val layer: URLayer[
    PortfolioService & InvestmentAccountRepository & PortfolioPlanRepository,
    GoalService
  ] =
    ZLayer.derive[GoalService]

}
