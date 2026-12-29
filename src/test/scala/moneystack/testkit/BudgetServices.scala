package moneystack.testkit

import moneystack.service.budget.{
  BudgetPlanService,
  InsightService,
  MergeService,
  MoneyService,
  TransactionTemplateService
}

final case class BudgetServices(
    money: MoneyService,
    plans: BudgetPlanService,
    insights: InsightService,
    merges: MergeService,
    templates: TransactionTemplateService
)
