package moneystack.http.response

import scala.compiletime.summonAll
import scala.deriving.Mirror

/**
  * Examples of case classes and enums. Tried after those of [[Sample]].
  */
trait SampleOfProducts {

  inline given derived[A](using mirror: Mirror.Of[A]): Sample[A] =
    inline mirror match {
      case product: Mirror.ProductOf[A] =>
        val fields = summonAll[Tuple.Map[product.MirroredElemTypes, Sample]].toList
          .asInstanceOf[List[Sample[Any]]]
        Sample(List(product.fromProduct(Tuple.fromArray(fields.map(_.values.head).toArray))))
      case sum: Mirror.SumOf[A] =>
        val cases = summonAll[Tuple.Map[sum.MirroredElemTypes, Sample]].toList
          .asInstanceOf[List[Sample[A]]]
        Sample(cases.flatMap(_.values))
    }

}
