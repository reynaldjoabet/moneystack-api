package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.model.KeyedEnum
import resourceserver.model.jose.Subject

/**
  * Who hands out the transactions of a user's banks.
  */
enum BankProvider(val key: String) derives CanEqual {

  /**
    * Banks of the USA and Canada.
    */
  case SimpleFin extends BankProvider("simplefin")

  /**
    * Banks of many countries.
    */
  case LunchFlow extends BankProvider("lunch_flow")

  /**
    * A bank of Ukraine.
    */
  case Monobank extends BankProvider("monobank")

  /**
    * Banks of New Zealand.
    */
  case Akahu extends BankProvider("akahu")

}

object BankProvider extends KeyedEnum[BankProvider] { def key(a: BankProvider) = a.key }

/**
  * Why a connection doesn't load everything.
  */
enum BankConnectionProblem(val key: String) derives CanEqual {

  /**
    * The provider doesn't take the tokens any more. Nothing is loaded until there are new ones.
    */
  case TokensRefused extends BankConnectionProblem("tokens_refused")

  /**
    * One of the banks wants the user to log in again, at the provider.
    */
  case BankLoginNeeded extends BankConnectionProblem("bank_login_needed")

  /**
    * The user has stored as much as they may.
    */
  case StorageFull extends BankConnectionProblem("storage_full")

  /**
    * The provider didn't answer as it should. It is tried again.
    */
  case Unavailable extends BankConnectionProblem("unavailable")

}

object BankConnectionProblem extends KeyedEnum[BankConnectionProblem] {
  def key(a: BankConnectionProblem) = a.key
}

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

/**
  * An account at a bank.
  *
  * @param balanceMinor
  *   what the provider said at `balanceAt`
  * @param budgetAccountId
  *   where its transactions go. None loads none
  * @param since
  *   older transactions are left out
  */
final case class ConnectedBankAccount(
    id: ConnectedBankAccountId,
    bankConnectionId: BankConnectionId,
    name: Title,
    institution: Option[Title],
    currency: CurrencyCode,
    balanceMinor: Option[Long],
    balanceAt: Option[Instant],
    budgetAccountId: Option[BudgetAccountId],
    since: Option[LocalDate]
)

final case class BankConnectionView(
    bankConnection: BankConnection,
    accounts: List[ConnectedBankAccount]
)

/**
  * @param budgetAccountId
  *   None stops loading its transactions, and keeps those that are there
  * @param since
  *   None is 180 days ago
  */
final case class BankAccountLink(
    budgetAccountId: Option[BudgetAccountId],
    since: Option[LocalDate]
)

/**
  * An account as a provider describes it.
  */
final case class ProviderAccount(
    id: ProviderAccountId,
    name: Title,
    institution: Option[Title],
    currency: CurrencyCode,
    balanceMinor: Option[Long]
)

/**
  * @param amount
  *   in major units, below zero for money that left the account
  * @param merchant
  *   who was paid, if the provider knows it
  */
final case class ProviderTransaction(
    id: ProviderTransactionId,
    date: LocalDate,
    amount: BigDecimal,
    description: String,
    merchant: Option[String],
    note: Option[String] = None
) derives CanEqual

/**
  * A connection whose turn it is, reserved for one server.
  *
  * @param reservation
  *   what this server finds only counts while no other one has reserved it since
  * @param accounts
  *   those that this round still has to load
  */
final case class DueBankConnection(
    id: BankConnectionId,
    reservation: Int,
    ownerId: Subject,
    provider: BankProvider,
    encryptedTokens: Array[Byte],
    accounts: List[DueBankAccount]
)

final case class DueBankAccount(
    id: ConnectedBankAccountId,
    providerAccountId: ProviderAccountId,
    budgetAccountId: BudgetAccountId,
    since: LocalDate,
    loadFrom: Instant
)

enum BankConnectionError derives CanEqual {

  case BankConnectionNotFound(id: BankConnectionId)
  case ConnectedBankAccountNotFound(id: ConnectedBankAccountId)
  case BudgetAccountNotFound(id: BudgetAccountId)

  /**
    * This server has no key to encrypt tokens with.
    */
  case NotSetUp

  /**
    * The provider says that they are wrong, or they can't be right.
    */
  case TokensRefused(provider: BankProvider)
  case TooManyRequests
  case ProviderUnavailable
  case TooManyBankConnections
  case OtherCurrency
  case SyncedJustNow

}
