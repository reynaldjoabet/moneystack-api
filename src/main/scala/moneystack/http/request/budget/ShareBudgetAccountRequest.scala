package moneystack.http.request.budget

import resourceserver.model.jose.Subject

final case class ShareBudgetAccountRequest(userId: Subject)
