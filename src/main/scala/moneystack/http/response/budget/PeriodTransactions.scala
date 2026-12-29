package moneystack.http.response.budget

import moneystack.model.budget.*
import moneystack.model.Period

final case class PeriodTransactions(period: Period, transactions: List[Transaction])
