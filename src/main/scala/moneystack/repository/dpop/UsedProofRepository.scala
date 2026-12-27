package moneystack.repository.dpop

import java.time.Instant

import zio.IO

import moneystack.model.dpop.ProofId
import moneystack.model.error.AuthError

/**
  * The proofs that were used, so that a stolen one cannot be sent again (RFC 9449 section 11.1).
  */
trait UsedProofRepository {

  /**
    * Records the proof until this time, that moment included, and says whether this was its first
    * use. Both in one step: of several calls at the same moment, exactly one gets `true`.
    */
  def useOnce(proof: ProofId, until: Instant): IO[AuthError.Unavailable, Boolean]
}
