package moneystack.model.budget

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
