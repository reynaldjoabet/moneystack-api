package moneystack.http.request.accounting

final case class SetReconciliationLinesClearedRequest(lines: List[LineRef], cleared: Boolean)
