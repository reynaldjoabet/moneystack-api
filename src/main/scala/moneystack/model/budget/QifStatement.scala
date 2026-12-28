package moneystack.model.budget

import java.time.LocalDate

import scala.util.Try

import moneystack.model.KeyedEnum

enum DateOrder(val key: String) derives CanEqual {

  case DayFirst   extends DateOrder("dmy")
  case MonthFirst extends DateOrder("mdy")

}

object DateOrder extends KeyedEnum[DateOrder] { def key(a: DateOrder) = a.key }

/**
  * QIF, one account at a time. Its dates don't say whether the day or the month comes first. That
  * is taken from the dates themselves when one of them can only be read one way; otherwise the
  * person who imports has to say it, because a wrong guess would be in every transaction.
  *
  * The parts of a split transaction are not read, only the whole.
  */
object QifStatement {

  private val AccountSections = Set("bank", "cash", "ccard", "oth a", "oth l")

  /**
    * The three numbers of a date, as they are written: `5/1/2026`, `5.1.26`, `5/ 1'26`.
    */
  private def dateParts(text: String): Option[(String, String, String)] =
    text.split("[/.\\-' ]+").toList match {
      case parts @ List(first, second, third)
          if parts.forall(part => part.nonEmpty && part.length <= 4 && part.forall(_.isDigit)) =>
        Some((first, second, third))
      case _ => None
    }

  /**
    * The first text of each field of a transaction, by its letter.
    */
  private final case class QifFields(line: Int, fields: Map[Char, String])

  def parse(qif: String, dateOrder: Option[DateOrder]): ParsedStatement = {
    val (sections, qifFields) = read(qif)
    if (sections == 0)
      ParsedStatement.refused("the file has no section of a bank account, cash or a credit card")
    else if (sections > 1)
      ParsedStatement.refused("the file has several accounts, import one at a time")
    else {
      val dates = qifFields.flatMap(_.fields.get('D'))
      dateOrder.toRight(()).left.flatMap(_ => orderOf(dates)) match {
        case Left(problem) => ParsedStatement.refused(problem)
        case Right(order)  =>
          ParsedStatement.of(
            qifFields.map(found =>
              transaction(found, order).left.map(problem => s"line ${found.line}: $problem")
            )
          )
      }
    }
  }

  /**
    * How many sections with transactions there are, and the transactions.
    */
  private def read(qif: String): (Int, List[QifFields]) = {
    val found    = List.newBuilder[QifFields]
    var sections = 0
    var reading  = false
    var fields   = Map.empty[Char, String]
    var started  = 0
    def finish() = {
      if (reading && fields.nonEmpty) found += QifFields(started, fields)
      fields = Map.empty
    }
    qif.linesIterator.zipWithIndex.foreach { (text, index) =>
      val line = text.trim
      if (line.startsWith("!")) {
        finish()
        val header = line.toLowerCase
        reading = header.startsWith("!type:") && AccountSections(header.stripPrefix("!type:").trim)
        if (reading) sections += 1
      } else if (line == "^") finish()
      else if (line.nonEmpty) {
        if (fields.isEmpty) started = index + 1
        if (!fields.contains(line.head)) fields += line.head -> line.tail.trim
      }
    }
    finish()
    (sections, found.result())
  }

  private def orderOf(dates: List[String]): Either[String, DateOrder] = {
    val firstTwo = dates.flatMap(dateParts).collect {
      case (first, second, _) if first.length <= 2 => (first.toInt, second.toInt)
    }
    val dayFirst   = firstTwo.exists(_._1 > 12)
    val monthFirst = firstTwo.exists(_._2 > 12)
    if (dayFirst && monthFirst) Left("the dates are written in different ways")
    else if (dayFirst) Right(DateOrder.DayFirst)
    else if (monthFirst || firstTwo.isEmpty) Right(DateOrder.MonthFirst)
    else Left("the dates can be read in two ways, say which with dateOrder=dmy or dateOrder=mdy")
  }

  private def date(text: String, dateOrder: DateOrder): Either[String, LocalDate] = {
    val parsed = dateParts(text) match {
      // The year first is never ambiguous
      case Some((year, month, day)) if year.length == 4 =>
        Try(LocalDate.of(year.toInt, month.toInt, day.toInt)).toOption
      case Some((first, second, year)) if year.length == 4 || year.length <= 2 =>
        val (day, month) = dateOrder match {
          case DateOrder.DayFirst   => (first.toInt, second.toInt)
          case DateOrder.MonthFirst => (second.toInt, first.toInt)
        }
        val number = year.toInt
        // Two digits: of this century until 2069
        val fullYear =
          if (year.length == 4) number else if (number < 70) 2000 + number else 1900 + number
        Try(LocalDate.of(fullYear, month, day)).toOption
      case _ => None
    }
    parsed.toRight(s"invalid date $text")
  }

  private def transaction(
      qifFields: QifFields,
      dateOrder: DateOrder
  ): Either[String, StatementRow] = {
    import qifFields.*
    def text(letter: Char) = fields.get(letter).filter(_.nonEmpty)
    for {
      day        <- text('D').toRight("it has no date").flatMap(date(_, dateOrder))
      amountText <- text('T').orElse(text('U')).toRight("it has no amount")
      amount     <-
        BudgetCsv.amount(amountText).toRight(s"the amount is not a number: $amountText")
      title <- text('P').orElse(text('M')).toRight("it has no payee and no memo")
      row   <- StatementRow.of(
               line,
               day,
               amount,
               title,
               // In brackets it is the account of a transfer. After a slash comes a class
               text('L').filterNot(_.startsWith("[")).map(_.takeWhile(_ != '/')).filter(_.nonEmpty),
               text('M').filterNot(_ == title),
               None
             )
    } yield row
  }

}
