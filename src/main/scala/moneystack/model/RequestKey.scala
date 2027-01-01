package moneystack.model

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

type RequestKey = RequestKey.T

/**
  * What a client calls one request, so that the same one sent twice is done once.
  */
object RequestKey
    extends RefinedSubtype[
      String,
      DescribedAs[
        Match["""[ !#-\[\]-~]{1,255}"""],
        "Should be 1 to 255 printable ASCII characters without '\"' and '\\'"
      ]
    ]
