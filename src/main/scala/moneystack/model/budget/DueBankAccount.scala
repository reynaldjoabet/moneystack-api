package moneystack.model.budget

import java.time.{Instant, LocalDate}

final case class DueBankAccount(
    id: ConnectedBankAccountId,
    providerAccountId: ProviderAccountId,
    budgetAccountId: BudgetAccountId,
    since: LocalDate,
    loadFrom: Instant
)
