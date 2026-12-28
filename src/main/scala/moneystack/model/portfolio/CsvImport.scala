package moneystack.model.portfolio

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.LocalDate
import java.util.HexFormat

import moneystack.model.{Csv, InputLimits}
import moneystack.model.money.{CurrencyCode, DecimalText}
import moneystack.model.text.FreeText

/**
  * One parsed activity row. `symbol` is resolved to an asset by the service.
  */
final case class ActivityCsvRow(
    line: Int,
    date: LocalDate,
    kind: ActivityType,
    symbol: Option[Symbol],
    quantity: Option[BigDecimal],
    unitPrice: Option[BigDecimal],
    amount: Option[BigDecimal],
    fee: BigDecimal,
    currency: CurrencyCode,
    external: Boolean,
    note: Option[FreeText]
) {

  /**
    * Stable per account, so re-importing the same file adds nothing.
    */
  def key(investmentAccountId: InvestmentAccountId): String = {
    val raw = List(
      investmentAccountId.value.toString,
      date.toString,
      kind.key,
      symbol.fold("")(identity),
      quantity.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      unitPrice.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      amount.fold("")(_.bigDecimal.stripTrailingZeros.toPlainString),
      fee.bigDecimal.stripTrailingZeros.toPlainString,
      currency
    ).mkString("|")
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(raw.getBytes(UTF_8)))
  }

}

/**
  * Activity CSV with a header row. Columns (any order, case-insensitive): `date` (YYYY-MM-DD),
  * `type`, `currency` required; `symbol`, `quantity`, `unit_price` (or `price`), `amount`, `fee`,
  * `external`, `note` optional.
  */
object CsvImport {

  final case class ParsedActivityCsv(rows: List[ActivityCsvRow], errors: List[String])

  def parse(csv: String): ParsedActivityCsv = {
    val lines = csv.linesIterator.zipWithIndex.filter(_._1.trim.nonEmpty).toList
    lines match {
      case Nil                 => ParsedActivityCsv(Nil, List("the file is empty"))
      case (header, _) :: body =>
        val columns = splitLine(header).map(_.trim.toLowerCase.replace(' ', '_'))
        val missing = List("date", "type", "currency").filterNot(columns.contains)
        if (missing.nonEmpty)
          ParsedActivityCsv(Nil, List(s"missing columns: ${missing.mkString(", ")}"))
        else {
          val results = body.map { case (text, idx) => row(columns, splitLine(text), idx + 1) }
          ParsedActivityCsv(
            results.collect { case Right(r) => r },
            results.collect { case Left(e) => e }
          )
        }
    }
  }

  private def row(
      columns: List[String],
      cells: List[String],
      line: Int
  ): Either[String, ActivityCsvRow] = {
    val cellOf                                                = columns.zip(cells.map(_.trim)).toMap.filter(_._2.nonEmpty)
    def dec(name: String): Either[String, Option[BigDecimal]] =
      cellOf
        .get(name)
        .traverseOpt(v =>
          DecimalText.parse(v.replace(",", "")).toRight(s"line $line: $name is not a number: $v")
        )
    for {
      date <- cellOf
                .get("date")
                .toRight(s"line $line: date is required")
                .flatMap(d =>
                  scala.util
                    .Try(LocalDate.parse(d))
                    .toEither
                    .left
                    .map(_ => s"line $line: invalid date $d")
                )
                .flatMap(d => InputLimits.date(d).left.map(problem => s"line $line: $problem"))
      activityType <- cellOf
                        .get("type")
                        .toRight(s"line $line: type is required")
                        .flatMap(t => ActivityType.parse(t).left.map(e => s"line $line: $e"))
      currency <-
        cellOf
          .get("currency")
          .toRight(s"line $line: currency is required")
          .flatMap(c => CurrencyCode.either(c.toUpperCase).left.map(e => s"line $line: $e"))
      symbol <-
        cellOf
          .get("symbol")
          .traverseOpt(s => Symbol.either(s).left.map(e => s"line $line: invalid symbol $s ($e)"))
      quantity <- dec("quantity")
      price    <- dec("unit_price").flatMap(p => if (p.isDefined) Right(p) else dec("price"))
      amount   <- dec("amount")
      fee      <- dec("fee")
      note     <- cellOf
                .get("note")
                .traverseOpt(n => FreeText.either(n.take(8000)).left.map(e => s"line $line: $e"))
    } yield ActivityCsvRow(
      line,
      date,
      activityType,
      symbol,
      quantity,
      price,
      amount,
      fee.getOrElse(BigDecimal(0)),
      currency,
      cellOf.get("external").exists(v => Set("true", "yes", "1", "y").contains(v.toLowerCase)),
      note
    )
  }

  /**
    * Splits a CSV line, honouring double quotes and doubled quotes inside them.
    */
  def splitLine(line: String): List[String] = Csv.splitLine(line)

  extension [A](o: Option[A]) {

    private def traverseOpt[B](f: A => Either[String, B]): Either[String, Option[B]] =
      o.fold[Either[String, Option[B]]](Right(None))(a => f(a).map(Some(_)))

  }

}
