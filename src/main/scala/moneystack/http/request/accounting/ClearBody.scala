package moneystack.http.request.accounting

final case class ClearBody(lines: List[LineRef], cleared: Boolean)
