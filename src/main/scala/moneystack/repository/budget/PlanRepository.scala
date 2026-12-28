package moneystack.repository.budget

import java.time.LocalDate

import zio.{Schedule as _, *}

import moneystack.model.budget.*
import moneystack.repository.budget.BudgetColumnCodecs.{given, *}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Budgets (with category limits), schedules, objectives and automation rules, per owner.
  */
final class PlanRepository(database: CommonDatabase) {

  import PlanRepository.*

  def createBudget(budget: Budget): UIO[Budget] =
    database.runInTransaction {
      val budgetRow = BudgetRow.of(budget)
      val _         = sql"INSERT INTO budget.budgets ($BudgetCols) VALUES ($budgetRow)".update.run()
      budget.categoryLimits.foreach(l =>
        sql"INSERT INTO budget.category_limits (budget_id, category_id, amount_minor) VALUES (${budget.id}, $l)".update
          .run()
      )
      budget
    }

  def budgets(owner: Subject): UIO[List[Budget]] =
    database.runInTransaction {
      val budgetRows =
        sql"SELECT $BudgetCols FROM budget.budgets WHERE owner_id = $owner ORDER BY pinned DESC, name"
          .query[BudgetRow]
          .run()
      val limits =
        sql"""SELECT l.budget_id, l.category_id, l.amount_minor FROM budget.category_limits l
                         JOIN budget.budgets b ON b.id = l.budget_id WHERE b.owner_id = $owner"""
          .query[(BudgetId, CategoryLimit)]
          .run()
      val byBudget = limits.groupMap(_._1)(_._2)
      budgetRows.toList.map(r => r.toBudget(byBudget.get(r.id).fold(Nil)(_.toList)))
    }

  def deleteBudget(owner: Subject, budgetId: BudgetId): UIO[Boolean] =
    database.run(
      sql"DELETE FROM budget.budgets WHERE id = $budgetId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Notes and rollover resets of `owner`'s budgets.
    */
  def periodMarks(owner: Subject): UIO[List[BudgetPeriodMark]] =
    database.run(
      sql"""SELECT p.budget_id, p.period_start, p.note, p.rollover_reset FROM budget.budget_periods p
            JOIN budget.budgets b ON b.id = p.budget_id WHERE b.owner_id = $owner"""
        .query[BudgetPeriodMark]
        .run()
        .toList
    )

  /**
    * Sets the note, keeping the rollover reset.
    */
  def setPeriodNote(
      budgetId: BudgetId,
      start: LocalDate,
      note: Option[String]
  ): UIO[BudgetPeriodMark] =
    database.run(
      sql"""INSERT INTO budget.budget_periods (budget_id, period_start, note) VALUES ($budgetId, $start, $note)
            ON CONFLICT (budget_id, period_start) DO UPDATE SET note = EXCLUDED.note RETURNING $MarkCols"""
        .returning[BudgetPeriodMark]
        .run()
        .head
    )

  /**
    * Sets the rollover reset, keeping the note.
    */
  def setRolloverReset(
      budgetId: BudgetId,
      start: LocalDate,
      reset: Boolean
  ): UIO[BudgetPeriodMark] =
    database.run(
      sql"""INSERT INTO budget.budget_periods (budget_id, period_start, rollover_reset) VALUES ($budgetId, $start, $reset)
            ON CONFLICT (budget_id, period_start) DO UPDATE SET rollover_reset = EXCLUDED.rollover_reset
            RETURNING $MarkCols""".returning[BudgetPeriodMark].run().head
    )

  def createSchedule(schedule: Schedule): UIO[Schedule] =
    database.run(
      sql"INSERT INTO budget.schedules ($ScheduleCols) VALUES ($schedule) RETURNING $ScheduleCols"
        .returning[Schedule]
        .run()
        .head
    )

  def schedules(owner: Subject): UIO[List[Schedule]] =
    database.run(
      sql"SELECT $ScheduleCols FROM budget.schedules WHERE owner_id = $owner ORDER BY title"
        .query[Schedule]
        .run()
        .toList
    )

  def setScheduleActive(
      owner: Subject,
      scheduleId: ScheduleId,
      active: Boolean
  ): UIO[Option[Schedule]] =
    database.run(
      sql"UPDATE budget.schedules SET active = $active WHERE id = $scheduleId AND owner_id = $owner RETURNING $ScheduleCols"
        .returning[Schedule]
        .run()
        .headOption
    )

  /**
    * Moves occurrence `index`, if it is still the next one, to another day, or back to its own with
    * `None`.
    */
  def moveNext(
      owner: Subject,
      scheduleId: ScheduleId,
      index: Int,
      to: Option[LocalDate]
  ): UIO[Option[Schedule]] =
    database.run(
      sql"""UPDATE budget.schedules SET moved_to = $to WHERE id = $scheduleId AND owner_id = $owner AND next_index = $index
            RETURNING $ScheduleCols""".returning[Schedule].run().headOption
    )

  def createObjective(objective: Objective): UIO[Objective] =
    database.run(
      sql"INSERT INTO budget.objectives ($ObjectiveCols) VALUES ($objective) RETURNING $ObjectiveCols"
        .returning[Objective]
        .run()
        .head
    )

  def objectives(owner: Subject): UIO[List[Objective]] =
    database.run(
      sql"SELECT $ObjectiveCols FROM budget.objectives WHERE owner_id = $owner ORDER BY archived, name"
        .query[Objective]
        .run()
        .toList
    )

  def setObjectiveArchived(
      owner: Subject,
      objectiveId: ObjectiveId,
      archived: Boolean
  ): UIO[Option[Objective]] =
    database.run(
      sql"UPDATE budget.objectives SET archived = $archived WHERE id = $objectiveId AND owner_id = $owner RETURNING $ObjectiveCols"
        .returning[Objective]
        .run()
        .headOption
    )

  def createRule(rule: Rule): UIO[Rule] =
    database.run(
      sql"INSERT INTO budget.rules ($RuleCols) VALUES ($rule) RETURNING $RuleCols"
        .returning[Rule]
        .run()
        .head
    )

  def rules(owner: Subject): UIO[List[Rule]] =
    database.run(
      sql"SELECT $RuleCols FROM budget.rules WHERE owner_id = $owner ORDER BY position, created_at"
        .query[Rule]
        .run()
        .toList
    )

  def deleteRule(owner: Subject, ruleId: RuleId): UIO[Boolean] =
    database.run(
      sql"DELETE FROM budget.rules WHERE id = $ruleId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Adds to the rules' match counts, in one transaction.
    */
  def recordMatches(counts: Map[RuleId, Long]): UIO[Unit] = {
    val positive = counts.filter(_._2 > 0)
    // In id order, so two runs at once lock the rows in the same order and can't deadlock.
    ZIO
      .unless(positive.isEmpty)(
        database.runInTransaction(positive.toList.sortBy(_._1.value).foreach { (ruleId, count) =>
          sql"UPDATE budget.rules SET match_count = match_count + $count WHERE id = $ruleId".update
            .run()
        })
      )
      .unit
  }

}

object PlanRepository {

  /**
    * In the order of [[BudgetColumnCodecs.BudgetRow]]'s fields.
    */
  private val BudgetCols = SqlLiteral(
    """id, owner_id, name, amount_minor, currency, recurrence, period_length, start_date, end_date, wallet_ids, category_ids,
       excluded_category_ids, income, rollover, pinned, archived, created_at"""
  )

  private val MarkCols = SqlLiteral("budget_id, period_start, note, rollover_reset")

  private val ScheduleCols = SqlLiteral(
    """id, owner_id, kind, title, wallet_id, tx_kind, amount_minor, category_id, payee_id, note, frequency, every,
       start_date, end_date, max_occurrences, auto_pay, remind_days_before, next_index, active, created_at, last_day_of_month, moved_to"""
  )

  private val ObjectiveCols = SqlLiteral(
    "id, owner_id, kind, name, target_minor, currency, due_date, counterparty, archived, created_at"
  )

  private val RuleCols = SqlLiteral(
    "id, owner_id, name, position, enabled, match_all, conditions, actions, match_count, created_at"
  )

  /**
    * Moves a schedule on to occurrence `next` inside the caller's transaction, if it is still at
    * `expected`: of two requests recording the same occurrence, only one moves it.
    */
  def advance(scheduleId: ScheduleId, expected: Int, next: Int)(using DbTx): Boolean =
    sql"UPDATE budget.schedules SET next_index = $next, moved_to = NULL WHERE id = $scheduleId AND next_index = $expected".update
      .run() > 0

  val layer: URLayer[CommonDatabase, PlanRepository] = ZLayer.derive[PlanRepository]

}
