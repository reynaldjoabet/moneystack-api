package moneystack.model.budget

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.LocalDate
import java.util.HexFormat

import moneystack.model.{FreeText, InputLimits, Title}

/**
  * A transaction in a file of a bank.
  *
  * @param line
  *   its line in the file, or its position among the transactions when the format has no lines
  * @param category
  *   a name, resolved by the service
  * @param payee
  *   a name, resolved by the service
  * @param bankTransactionId
  *   the bank's own id of it, unique within the account
  */
final case class StatementRow(
    line: Int,
    date: LocalDate,
    kind: TransactionKind,
    amountMinor: Long,
    title: Title,
    category: Option[String],
    payee: Option[String],
    note: Option[FreeText],
    bankTransactionId: Option[String] = None
) {

  /**
    * Stable per account, so re-importing a statement adds nothing. With an id of the bank, two
    * equal purchases on one day stay two.
    */
  def key(budgetAccountId: BudgetAccountId): String = {
    val account = budgetAccountId.value.toString
    val raw     = bankTransactionId match {
      case Some(id) => List(account, "bank", id)
      case None     =>
        List(account, date.toString, kind.key, amountMinor.toString, title.trim.toLowerCase)
    }
    HexFormat
      .of()
      .formatHex(MessageDigest.getInstance("SHA-256").digest(raw.mkString("|").getBytes(UTF_8)))
  }

}

object StatementRow {

  /**
    * From an amount in major units, whose sign says which way the money went.
    */
  def of(
      line: Int,
      date: LocalDate,
      amount: BigDecimal,
      title: String,
      category: Option[String],
      note: Option[String],
      bankTransactionId: Option[String]
  ): Either[String, StatementRow] = {
    val minor = (amount.abs * 100).setScale(0, BigDecimal.RoundingMode.HALF_EVEN)
    for {
      checkedDate <- InputLimits.date(date)
      _           <- Either.cond(minor != 0, (), "the amount must not be zero")
      _           <- Either.cond(minor.isValidLong, (), "the amount is too large")
      title       <- Title.either(title.trim.take(200))
    } yield StatementRow(
      line,
      checkedDate,
      if (amount < 0) TransactionKind.Expense else TransactionKind.Income,
      minor.toLong,
      title,
      category,
      None,
      note.flatMap(text => FreeText.option(text.take(8000))),
      bankTransactionId
    )
  }

}
