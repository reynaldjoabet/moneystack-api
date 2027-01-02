package moneystack.repository.portfolio

import zio.*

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

  // Before and after the accounts, in the order of `ContributionLimit`'s fields
  private val LimitColumns =
    SqlLiteral("id, owner_id, name, contribution_year, limit_amount, currency")

  private val LimitPeriodColumns = SqlLiteral("start_date, end_date")

  def createLimit(contributionLimit: ContributionLimit): UIO[ContributionLimit] =
    database.transactAs(contributionLimit.ownerId) {
      val _ =
        sql"""INSERT INTO portfolio.contribution_limits ($LimitColumns, $LimitPeriodColumns)
              VALUES (${contributionLimit.id}, ${contributionLimit.ownerId}, ${contributionLimit.name},
                      ${contributionLimit.year}, ${contributionLimit.limitAmount}, ${contributionLimit.currency},
                      ${contributionLimit.startDate}, ${contributionLimit.endDate})""".update.run()
      val _ = batchUpdate(contributionLimit.accountIds)(a =>
        sql"INSERT INTO portfolio.contribution_limit_accounts (limit_id, account_id) VALUES (${contributionLimit.id}, $a)".update
      )
      contributionLimit
    }

  def limits(owner: Subject): UIO[List[ContributionLimit]] =
    database.readAs(owner)(
      sql"""SELECT $LimitColumns,
                   ARRAY(SELECT a.account_id FROM portfolio.contribution_limit_accounts a
                         WHERE a.limit_id = l.id ORDER BY a.account_id),
                   $LimitPeriodColumns
            FROM portfolio.contribution_limits l WHERE owner_id = $owner
            ORDER BY contribution_year DESC, name"""
        .query[ContributionLimit]
        .run()
        .toList
    )

  def deleteLimit(owner: Subject, limitId: LimitId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.contribution_limits WHERE id = $limitId AND owner_id = $owner".update
        .run() > 0
    )

  // Before the funding, in the order of `Goal`'s fields. `created_at` follows it
  private val GoalColumns = SqlLiteral(
    "id, owner_id, name, target_amount, currency, target_date, monthly_contribution, expected_return"
  )

  def createGoal(goal: Goal): UIO[Goal] =
    database.transactAs(goal.ownerId) {
      val savedGoal =
        sql"""INSERT INTO portfolio.goals ($GoalColumns, created_at)
              VALUES (${goal.id}, ${goal.ownerId}, ${goal.name}, ${goal.targetAmount}, ${goal.currency},
                      ${goal.targetDate}, ${goal.monthlyContribution}, ${goal.expectedAnnualReturn}, ${goal.createdAt})
              RETURNING $GoalColumns, ${goal.funding}::jsonb, created_at"""
          .returning[Goal]
          .run()
          .head
      // A statement of its own: the policy of this table looks for the goal, which must be there
      val _ = batchUpdate(goal.funding)(f =>
        sql"INSERT INTO portfolio.goal_funding (goal_id, account_id, share_bps) VALUES (${goal.id}, ${f.accountId}, ${f.shareBps})".update
      )
      savedGoal
    }

  def goals(owner: Subject): UIO[List[Goal]] =
    database.readAs(owner)(
      sql"""SELECT $GoalColumns,
                   (SELECT coalesce(jsonb_agg(jsonb_build_object('accountId', f.account_id, 'shareBps', f.share_bps)
                                              ORDER BY f.account_id), '[]')
                    FROM portfolio.goal_funding f WHERE f.goal_id = g.id),
                   created_at
            FROM portfolio.goals g WHERE owner_id = $owner ORDER BY created_at"""
        .query[Goal]
        .run()
        .toList
    )

  def deleteGoal(owner: Subject, goalId: GoalId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM portfolio.goals WHERE id = $goalId AND owner_id = $owner".update.run() > 0
    )

}

object PortfolioPlanRepository {

  val layer: URLayer[UserDatabase, PortfolioPlanRepository] =
    ZLayer.derive[PortfolioPlanRepository]

}
