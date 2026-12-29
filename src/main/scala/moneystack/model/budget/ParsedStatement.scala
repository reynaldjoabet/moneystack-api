package moneystack.model.budget

final case class ParsedStatement(rows: List[StatementRow], errors: List[String])

object ParsedStatement {

  def refused(error: String): ParsedStatement = ParsedStatement(Nil, List(error))

  def of(results: List[Either[String, StatementRow]]): ParsedStatement =
    ParsedStatement(results.collect { case Right(r) => r }, results.collect { case Left(e) => e })

}
