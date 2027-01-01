package moneystack.repository.portfolio

import zio.*

import moneystack.model.money.Bps
import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Allocation targets, contribution limits and goals, per owner.
  */
final class PortfolioPlanRepository(database: UserDatabase) {

  /**
    * Replaces the owner's targets under one taxonomy.
    */
  def setTargets(owner: Subject, taxonomy: Taxonomy, targets: List[AllocationTarget]): UIO[Unit] =
    database.transactAs(owner) {
      val _ =
        sql"DELETE FROM portfolio.allocation_targets WHERE owner_id = $owner AND taxonomy = $taxonomy".update
          .run()
      val _ = batchUpdate(targets)(t =>
        sql"INSERT INTO portfolio.allocation_targets (id, owner_id, taxonomy, category, weight_bps) VALUES ($t)".update
      )
    }

  def targets(owner: Subject, taxonomy: Taxonomy): UIO[List[AllocationTarget]] =
    database.readAs(owner)(
      sql"""SELECT id, owner_id, taxonomy, category, weight_bps FROM portfolio.allocation_targets
            WHERE owner_id = $owner AND taxonomy = $taxonomy ORDER BY category"""
        .query[AllocationTarget]
        .run()
        .toList
    )

  private val LimitColumns = SqlLiteral(
    "id, owner_id, name, contribution_year, limit_amount, currency, start_date, end_date"
  )

  def createLimit(contributionLimit: ContributionLimit): UIO[ContributionLimit] =
    database.transactAs(contributionLimit.ownerId) {
      val contributionLimitRow = ContributionLimitRow.of(contributionLimit)
      val _                    =
        sql"INSERT INTO portfolio.contribution_limits ($LimitColumns) VALUES ($contributionLimitRow)".update
          .run()
      val _ = batchUpdate(contributionLimit.accountIds)(a =>
        sql"INSERT INTO portfolio.contribution_limit_accounts (limit_id, account_id) VALUES (${contributionLimit.id}, $a)".update
      )
      contributionLimit
    }

  def limits(owner: Subject): UIO[List[ContributionLimit]] =
    database.readAs(owner) {
      val foundContributionLimitRows =
        sql"""SELECT $LimitColumns FROM portfolio.contribution_limits WHERE owner_id = $owner
                           ORDER BY contribution_year DESC, name"""
          .query[ContributionLimitRow]
          .run()
      val accounts =
        sql"""SELECT la.limit_id, la.account_id FROM portfolio.contribution_limit_accounts la
                           JOIN portfolio.contribution_limits l ON l.id = la.limit_id WHERE l.owner_id = $owner
                           ORDER BY la.account_id""".query[(LimitId, InvestmentAccountId)].run()
      val accountsByLimit =
        accounts.groupMap((limitId, _) => limitId)((_, investmentAccountId) => investmentAccountId)
      foundContributionLimitRows
        .map(l => l.toLimit(accountsByLimit.getOrElse(l.id, Vector.empty).toList))
        .toList
    }

  def deleteLimit(owner: Subject, limitId: LimitId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.contribution_limits WHERE id = $limitId AND owner_id = $owner".update
        .run() > 0
    )

  private val GoalColumns =
    SqlLiteral("id, owner_id, name, target_amount, currency, target_date, monthly_contribution, expected_return, created_at")

  def createGoal(goal: Goal): UIO[Goal] =
    database.transactAs(goal.ownerId) {
      val goalRow      = GoalRow.of(goal)
      val savedGoalRow =
        sql"INSERT INTO portfolio.goals ($GoalColumns) VALUES ($goalRow) RETURNING $GoalColumns"
          .returning[GoalRow]
          .run()
          .head
      val _ = batchUpdate(goal.funding)(f =>
        sql"INSERT INTO portfolio.goal_funding (goal_id, account_id, share_bps) VALUES (${goal.id}, ${f.accountId}, ${f.shareBps})".update
      )
      savedGoalRow.toGoal(goal.funding)
    }

  def goals(owner: Subject): UIO[List[Goal]] =
    database.readAs(owner) {
      val goalRows =
        sql"SELECT $GoalColumns FROM portfolio.goals WHERE owner_id = $owner ORDER BY created_at"
          .query[GoalRow]
          .run()
      val funding = sql"""SELECT f.goal_id, f.account_id, f.share_bps FROM portfolio.goal_funding f
                          JOIN portfolio.goals g ON g.id = f.goal_id WHERE g.owner_id = $owner
                          ORDER BY f.account_id""".query[(GoalId, InvestmentAccountId, Bps)].run()
      val fundingByGoal = funding.groupMap((goalId, _, _) => goalId)(
        (_, investmentAccountId, bps) => GoalFunding(investmentAccountId, bps)
      )
      goalRows.map(g => g.toGoal(fundingByGoal.getOrElse(g.id, Vector.empty).toList)).toList
    }

  def deleteGoal(owner: Subject, goalId: GoalId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.goals WHERE id = $goalId AND owner_id = $owner".update.run() > 0
    )

}

object PortfolioPlanRepository {

  val layer: URLayer[UserDatabase, PortfolioPlanRepository] =
    ZLayer.derive[PortfolioPlanRepository]

}
