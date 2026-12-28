package moneystack.model.budget

import resourceserver.model.jose.Subject

/**
  * Which transactions `user` asks for.
  *
  * @param wallets
  *   where they are looked for: some of `visible`
  * @param visible
  *   all wallets the user can see. What a transaction says about another wallet is not searched
  * @param converted
  *   the limits for the wallets whose amounts are compared in another currency, instead of `min`
  *   and `max`
  */
final case class TransactionQuery(
    user: Subject,
    wallets: List[WalletId],
    visible: List[WalletId],
    period: Period,
    category: Option[CategoryId],
    search: Option[TransactionSearch],
    tags: List[TagId],
    excludedTags: List[TagId],
    min: Option[Long],
    max: Option[Long],
    converted: List[(List[WalletId], AmountLimits)],
    limit: Int
)

/**
  * Text in the title or the note, or an exact amount if it can be read as one.
  */
final case class TransactionSearch(text: String, amountMinor: Option[Long])

object TransactionSearch {

  /**
    * The time for a search grows with its length too, and it looks at every note.
    */
  val MaxLength = 100

  /**
    * `None` for a blank text, which asks for nothing.
    */
  def parse(raw: String): Option[TransactionSearch] =
    Option(raw.trim)
      .filter(_.nonEmpty)
      .map(text =>
        TransactionSearch(
          text,
          BudgetCsv.amount(text).map(_.abs * 100).filter(_.isValidLong).map(_.toLongExact)
        )
      )

}
