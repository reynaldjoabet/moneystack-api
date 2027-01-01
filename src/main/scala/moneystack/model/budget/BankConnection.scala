package moneystack.model.budget

import java.time.Instant

import moneystack.model.Title

/**
  * @param status
  *   whether the worker still has to connect it
  * @param syncedAt
  *   when everything had been loaded
  * @param problemDetail
  *   what the provider says about the problem
  */
final case class BankConnection(
    id: BankConnectionId,
    provider: BankProvider,
    name: Title,
    status: BankConnectionStatus,
    createdAt: Instant,
    syncedAt: Option[Instant],
    nextSyncAt: Instant,
    problem: Option[BankConnectionProblem],
    problemDetail: Option[String]
)
