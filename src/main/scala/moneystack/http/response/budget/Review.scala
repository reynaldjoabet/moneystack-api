package moneystack.http.response.budget

/**
  * `waiting` counts everything that waits for review, also what `items` leaves out.
  */
final case class Review(waiting: Int, items: List[ReviewItem])
