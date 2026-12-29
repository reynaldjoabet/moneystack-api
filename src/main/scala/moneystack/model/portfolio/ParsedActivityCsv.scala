package moneystack.model.portfolio

final case class ParsedActivityCsv(rows: List[ActivityCsvRow], errors: List[String])
