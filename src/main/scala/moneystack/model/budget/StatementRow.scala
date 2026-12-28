package moneystack.model.budget

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.LocalDate
import java.util.HexFormat

import moneystack.model.{InputLimits, KeyedEnum}
import moneystack.model.text.{FreeText, Title}

enum StatementFormat(val key: String) derives CanEqual {

  case Csv extends StatementFormat("csv")

  /**
    * Also what some banks call QFX.
    */
  case Ofx extends StatementFormat("ofx")
  case Qif extends StatementFormat("qif")

}

object StatementFormat extends KeyedEnum[StatementFormat] { def key(a: StatementFormat) = a.key }

/**
  * A transaction in a file of a bank; `category` and `payee` are names, resolved by the service.
  * `line` is its line in the file, or its position among the transactions when the format has no
  * lines.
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
    /**
      * The bank's own id of it, unique within the account.
      */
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

final case class ParsedStatement(rows: List[StatementRow], errors: List[String])

object ParsedStatement {

  def refused(error: String): ParsedStatement = ParsedStatement(Nil, List(error))

  def of(results: List[Either[String, StatementRow]]): ParsedStatement =
    ParsedStatement(results.collect { case Right(r) => r }, results.collect { case Left(e) => e })

}
