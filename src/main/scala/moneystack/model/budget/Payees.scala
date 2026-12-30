package moneystack.model.budget

/**
  * Finds the payee that a title of a transaction names.
  */
object Payees {

  /**
    * Lower-case letters only, single-spaced: "AMZN Mktp US*2K4" and "amzn mktp us" compare equal.
    */
  def normalize(s: String): String =
    s.toLowerCase
      .map(c => if (c.isLetter) c else ' ')
      .split("\\s+")
      .filter(_.nonEmpty)
      .mkString(" ")

  /**
    * The payee for a transaction title: an exact match on name or alias wins, then the longest name
    * or alias contained in the title.
    */
  def find(payees: List[Payee], title: String): Option[Payee] = finder(payees)(title)

  /**
    * As [[find]], for many titles: the names and aliases are prepared only once.
    */
  def finder(payees: List[Payee]): String => Option[Payee] = {
    val named   = payees.flatMap(p => (p.name :: p.aliases).map(normalize(_) -> p)).toVector
    val exact   = named.reverseIterator.toMap // the first of several with the same name
    val phrases = named.filter((name, _) => name.nonEmpty)
    // With the spaces, only whole words match
    val keywordSearch = KeywordSearch(phrases.map((name, _) => s" $name "))
    title => {
      val text = normalize(title)
      exact
        .get(text)
        .orElse(keywordSearch.longestIn(s" $text ").map { index =>
          val (_, payee) = phrases(index)
          payee
        })
    }
  }

}
