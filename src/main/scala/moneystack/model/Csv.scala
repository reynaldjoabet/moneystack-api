package moneystack.model

/**
  * Lines of comma-separated values (RFC 4180): cells in quotes, with doubled quotes inside them.
  */
object Csv {

  def splitLine(line: String): List[String] = {
    val cells  = List.newBuilder[String]
    val cell   = new StringBuilder
    var quoted = false
    var index  = 0
    while (index < line.length) {
      val character = line.charAt(index)
      if (quoted) {
        if (character == '"' && index + 1 < line.length && line.charAt(index + 1) == '"') {
          cell += '"'; index += 1
        } else if (character == '"') quoted = false
        else cell += character
      } else if (character == '"') quoted = true
      else if (character == ',') { cells += cell.result(); cell.clear() }
      else cell += character
      index += 1
    }
    cells += cell.result()
    cells.result()
  }

  /**
    * In quotes when it holds a comma, a quote or a line break.
    */
  def cell(text: String): String =
    if (text.exists(c => c == ',' || c == '"' || c == '\n' || c == '\r'))
      "\"" + text.replace("\"", "\"\"") + "\""
    else text

  /**
    * What makes a spreadsheet read a cell as a formula, also in a file that somebody else filled.
    */
  private def startsFormula(text: String): Boolean =
    text.headOption.exists(first => "=+-@\t\r\n\uFF1D\uFF0B\uFF0D\uFF20".indexOf(first.toInt) >= 0)

  /**
    * A text that people typed, for a file that is opened in a spreadsheet: with a `'` in front when
    * it would be a formula there, which could send the other cells to a website.
    */
  def escapeFormula(text: String): String = if (startsFormula(text)) s"'$text" else text

  /**
    * The text that [[escapeFormula]] was given.
    */
  def unescapeFormula(text: String): String =
    if (text.startsWith("'") && startsFormula(text.drop(1))) text.drop(1) else text

  def row(cells: List[String]): String = cells.map(cell).mkString(",")

}
