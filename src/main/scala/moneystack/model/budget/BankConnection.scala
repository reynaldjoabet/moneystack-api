package moneystack.model.budget

import java.time.Instant

import moneystack.model.Title

/**
  * @param syncedAt
  *   when everything had been loaded
  * @param problemDetail
  *   what the provider says about the problem
  */
final case class BankConnection(
    id: BankConnectionId,
    provider: BankProvider,
    name: Title,
    createdAt: Instant,
    syncedAt: Option[Instant],
    nextSyncAt: Instant,
    problem: Option[BankConnectionProblem],
    problemDetail: Option[String]
)
