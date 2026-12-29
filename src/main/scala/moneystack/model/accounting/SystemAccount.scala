package moneystack.model.accounting

import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

import moneystack.model.Title

/**
  * Accounts created by `LedgerService.bootstrap`; ids are derived from the code so they're stable.
  */
final case class SystemAccount(code: AccountCode, name: Title, accountType: AccountType) {

  val id: LedgerAccountId = LedgerAccountId.assume(
    UUID.nameUUIDFromBytes(s"moneystack.ledger.${code.value}".getBytes(UTF_8))
  )

}
