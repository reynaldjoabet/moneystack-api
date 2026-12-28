package moneystack.model.budget

import java.time.format.DateTimeFormatter
import java.time.LocalDate

import scala.util.Try

import moneystack.model.money.{CurrencyCode, DecimalText}

/**
  * OFX, in both of its forms: the older one, whose fields have no closing tags, and XML. It is read
  * as text and not with an XML parser: that couldn't read the older form, and there is nothing to
  * resolve or expand in what is read this way.
  *
  * One statement of one account. The bank's id of each transaction is its key, so a statement that
  * overlaps with an earlier one adds only what is new.
  */
object OfxStatement {

  private val Opening = "<STMTTRN>"
  private val Closing = "</STMTTRN>"

  def parse(ofx: String, currency: CurrencyCode): ParsedStatement = {
    val upper      = ofx.toUpperCase(java.util.Locale.ROOT)
    val statements = count(upper, "<STMTRS>") + count(upper, "<CCSTMTRS>")
    val currencies = values(ofx, upper, "CURDEF").distinct
    // An upper case letter can be longer than the lower case one, and then the positions differ
    if (upper.length != ofx.length) ParsedStatement.refused("the file has unexpected characters")
    else if (statements == 0) ParsedStatement.refused("the file has no statement of an account")
    else if (statements > 1)
      ParsedStatement.refused("the file has several statements, import one account at a time")
    else if (currencies.exists(code => !code.equalsIgnoreCase(currency)))
      ParsedStatement.refused(s"the statement isn't in the account's currency, $currency")
    else {
      val blocks = blocksOf(ofx, upper, 0, Nil)
      ParsedStatement.of(blocks.zipWithIndex.map { case (block, index) =>
        transaction(block, index + 1).left.map(problem => s"transaction ${index + 1}: $problem")
      })
    }
  }

  @scala.annotation.tailrec
  private def count(text: String, tag: String, from: Int = 0, found: Int = 0): Int =
    text.indexOf(tag, from) match {
      case -1 => found
      case at => count(text, tag, at + tag.length, found + 1)
    }

  @scala.annotation.tailrec
  private def blocksOf(ofx: String, upper: String, from: Int, found: List[String]): List[String] = {
    val start = upper.indexOf(Opening, from)
    val end   = if (start < 0) -1 else upper.indexOf(Closing, start)
    if (end < 0) found.reverse
    else
      blocksOf(
        ofx,
        upper,
        end + Closing.length,
        ofx.substring(start + Opening.length, end) :: found
      )
  }

  /**
    * The texts after each `<name>`, until the next tag or the end of the line.
    */
  private def values(text: String, upper: String, name: String): List[String] = {
    val tag = s"<$name>"

    @scala.annotation.tailrec
    def next(from: Int, found: List[String]): List[String] = upper.indexOf(tag, from) match {
      case -1 => found.reverse
      case at =>
        val start = at + tag.length
        val end   = text.indexWhere(c => c == '<' || c == '\n' || c == '\r', start)
        val until = if (end < 0) text.length else end
        next(until, unescaped(text.substring(start, until)).trim :: found)
    }

    next(0, Nil).filter(_.nonEmpty)
  }

  // The ampersand last, or `&amp;lt;` would become `<`
  private def unescaped(text: String): String =
    text
      .replace("&lt;", "<")
      .replace("&gt;", ">")
      .replace("&nbsp;", " ")
      .replace("&quot;", "\"")
      .replace("&apos;", "'")
      .replace("&amp;", "&")

  private def transaction(block: String, line: Int): Either[String, StatementRow] = {
    val upper               = block.toUpperCase(java.util.Locale.ROOT)
    def field(name: String) = values(block, upper, name).headOption
    for {
      posted <- field("DTPOSTED").toRight("it has no date")
      date   <- Try(LocalDate.parse(posted.take(8), DateTimeFormatter.BASIC_ISO_DATE)).toOption
                .toRight(s"invalid date $posted")
      text   <- field("TRNAMT").toRight("it has no amount")
      amount <- DecimalText
                  .parse(text.replace(',', '.'))
                  .toRight(s"the amount is not a number: $text")
      memo   = field("MEMO")
      title <- field("NAME").orElse(memo).orElse(field("TRNTYPE")).toRight("it has no name")
      row   <-
        StatementRow.of(
          line,
          date,
          amount,
          title,
          None,
          memo.filterNot(_ == title),
          field("FITID").map(_.take(255))
        )
    } yield row
  }

}
