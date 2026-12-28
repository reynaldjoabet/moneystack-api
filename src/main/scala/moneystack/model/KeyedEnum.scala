package moneystack.model

/**
  * For the companion of an enum whose cases have a key, which is their name in JSON and in the
  * database.
  */
private[model] trait KeyedEnum[A] {

  def values: Array[A]
  def key(a: A): String

  def parse(s: String): Either[String, A] =
    values.find(key(_) == s.toLowerCase).toRight(s"unknown value: $s")

  def render(a: A): String = key(a)

}
