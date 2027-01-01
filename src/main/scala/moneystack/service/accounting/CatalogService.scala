package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{
  CreateContactRequest,
  CreateItemRequest,
  CreateTaxRateRequest
}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.repository.accounting.{ContactRepository, ItemRepository, TaxRateRepository}
import moneystack.repository.UserDatabase
import AccountingChecks.*

/**
  * Contacts, tax rates and the item catalogue.
  */
final class CatalogService(database: UserDatabase, posting: PostingService) {

  def contacts(contactKind: Option[ContactKind]): UIO[List[Contact]] =
    database.connectWithoutUser(ContactRepository.list(contactKind))

  def createContact(createContactRequest: CreateContactRequest): UIO[Contact] =
    Clock.instant.flatMap { now =>
      val contactId = ContactId.assume(UUID.randomUUID())
      database.connectWithoutUser(
        ContactRepository.create(
          Contact(
            contactId,
            createContactRequest.kind,
            createContactRequest.name,
            createContactRequest.email,
            createContactRequest.currency.getOrElse(posting.baseCurrency),
            active = true,
            now
          )
        )
      )
    }

  def setContactActive(contactId: ContactId, active: Boolean): UIO[Option[Contact]] =
    database.connectWithoutUser(ContactRepository.setActive(contactId, active))

  def taxRates: UIO[List[TaxRate]] = database.connectWithoutUser(TaxRateRepository.list)

  /**
    * A code taken, also by a request at the same moment, is `DuplicateCode`.
    */
  def createTaxRate(createTaxRateRequest: CreateTaxRateRequest): IO[LedgerError, TaxRate] =
    Clock.instant.flatMap { now =>
      val taxRateId = TaxRateId.assume(UUID.randomUUID())
      database
        .connectWithoutUser(
          TaxRateRepository.create(
            TaxRate(
              taxRateId,
              createTaxRateRequest.code,
              createTaxRateRequest.name,
              createTaxRateRequest.rateBps,
              active = true,
              now
            )
          )
        )
        .someOrFail(LedgerError.DuplicateCode("tax rate", createTaxRateRequest.code.value))
    }

  def setTaxRateActive(taxRateId: TaxRateId, active: Boolean): UIO[Option[TaxRate]] =
    database.connectWithoutUser(TaxRateRepository.setActive(taxRateId, active))

  def items: UIO[List[Item]] = database.connectWithoutUser(ItemRepository.list)

  def createItem(createItemRequest: CreateItemRequest): IO[LedgerError, Item] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        val chart     = posting.chart
        val inventory = createItemRequest.kind == ItemKind.Inventory
        val duplicate = LedgerError.DuplicateCode("item", createItemRequest.sku.value)

        def ledgerAccount(ledgerAccountId: LedgerAccountId, expected: String)(
            accountType: AccountType => Boolean
        ): LedgerResult[LedgerAccountId] =
          chart.get(ledgerAccountId) match {
            case None                                   => Left(LedgerError.UnknownAccount(ledgerAccountId))
            case Some(a) if !accountType(a.accountType) =>
              Left(LedgerError.WrongAccountType(a.code, expected))
            case Some(_) => Right(ledgerAccountId)
          }

        for {
          incomeAccountId <-
            ledgerAccount(
              createItemRequest.incomeAccountId.getOrElse(SystemAccounts.Sales.id),
              "income"
            )(
              _.root == RootType.Income
            )
          expenseAccountId <- ledgerAccount(
                                createItemRequest.expenseAccountId.getOrElse(
                                  if (inventory) SystemAccounts.CostOfGoodsSold.id
                                  else SystemAccounts.GeneralExpenses.id
                                ),
                                if (inventory) "cost of sales or expense" else "expense or asset"
                              )(t =>
                                t.root == RootType.Expense || (!inventory && t.root == RootType.Asset)
                              )
          stock <-
            if (inventory)
              ledgerAccount(
                createItemRequest.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id),
                "inventory"
              )(
                _ == AccountType.Inventory
              ).map(Some(_))
            else Right(None)
          item <- ItemRepository
                    .create(
                      Item(
                        ItemId.assume(UUID.randomUUID()),
                        createItemRequest.sku,
                        createItemRequest.name,
                        createItemRequest.kind,
                        createItemRequest.sellPriceMinor,
                        createItemRequest.costPriceMinor,
                        incomeAccountId,
                        expenseAccountId,
                        stock,
                        active = true,
                        now
                      )
                    )
                    .toRight(duplicate)
        } yield item
      }
    }

  def setItemActive(itemId: ItemId, active: Boolean): UIO[Option[Item]] =
    database.connectWithoutUser(ItemRepository.setActive(itemId, active))

}
