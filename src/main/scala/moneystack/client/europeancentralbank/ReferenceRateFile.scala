package moneystack.client.europeancentralbank

import java.io.ByteArrayInputStream
import java.time.format.DateTimeParseException
import java.time.LocalDate

import scala.annotation.tailrec

import javax.xml.stream.{XMLInputFactory, XMLStreamConstants, XMLStreamException, XMLStreamReader}
import moneystack.model.money.{CurrencyCode, FxQuote}

/**
  * Reads a file with the euro's reference rates: a `Cube` with a `time` for each day, and in it one
  * with a `currency` and a `rate` for each currency. The rate is what one euro is worth.
  */
private[europeancentralbank] object ReferenceRateFile {

  // Also keeps out numbers such as 1e999999999, and what does not fit in the tables
  private val Rate = "[0-9]{1,9}(\\.[0-9]{1,10})?".r

  /**
    * Nothing of a file with one mistake, because then the rest cannot be trusted either.
    *
    * @return
    *   the rates, or what is wrong
    */
  def read(xml: Array[Byte]): Either[String, List[FxQuote]] =
    try rates(safeFactory.createXMLStreamReader(ByteArrayInputStream(xml)), None, Nil)
    catch { case _: XMLStreamException => Left("Not XML") }

  // A document may name other files to read, or texts that grow without end. This one has neither
  private def safeFactory: XMLInputFactory = {
    val factory = XMLInputFactory.newDefaultFactory()
    factory.setProperty(XMLInputFactory.SUPPORT_DTD, false)
    factory.setProperty(XMLInputFactory.IS_SUPPORTING_EXTERNAL_ENTITIES, false)
    factory
  }

  @tailrec
  private def rates(
      reader: XMLStreamReader,
      day: Option[LocalDate],
      found: List[FxQuote]
  ): Either[String, List[FxQuote]] =
    if (!reader.hasNext) checked(found.reverse)
    else if (reader.next() != XMLStreamConstants.START_ELEMENT || reader.getLocalName != "Cube")
      rates(reader, day, found)
    else
      (attribute(reader, "time"), attribute(reader, "currency")) match {
        case (Some(time), _) =>
          date(time) match {
            case None       => Left("A day is not a date")
            case parsedDate => rates(reader, parsedDate, found)
          }
        case (None, Some(currency)) =>
          fxQuote(day, currency, attribute(reader, "rate")) match {
            case Left(problem)  => Left(problem)
            case Right(fxQuote) => rates(reader, day, fxQuote :: found)
          }
        case (None, None) => rates(reader, day, found)
      }

  private def checked(fxQuotes: List[FxQuote]): Either[String, List[FxQuote]] =
    if (fxQuotes.isEmpty) Left("No rates")
    else if (fxQuotes.distinctBy(fxQuote => (fxQuote.to, fxQuote.date)).sizeIs != fxQuotes.size)
      Left("Two rates of one currency on one day")
    else Right(fxQuotes)

  private def fxQuote(
      day: Option[LocalDate],
      currency: String,
      rate: Option[String]
  ): Either[String, FxQuote] =
    for {
      date         <- day.toRight("A rate without a day")
      currencyCode <- CurrencyCode
                        .option(currency)
                        .filter(_ != CurrencyCode.EUR)
                        .toRight("A currency is not a code of three letters, or is the euro")
      number <- rate
                  .filter(Rate.matches)
                  .map(BigDecimal(_))
                  .filter(_ > 0)
                  .toRight("A rate is not a number above zero")
    } yield FxQuote(CurrencyCode.EUR, currencyCode, date, number)

  private def date(text: String): Option[LocalDate] =
    try Some(LocalDate.parse(text))
    catch { case _: DateTimeParseException => None }

  private def attribute(reader: XMLStreamReader, name: String): Option[String] =
    Option(reader.getAttributeValue(null, name))

}
