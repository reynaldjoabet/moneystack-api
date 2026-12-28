package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.CatalogApi
import moneystack.model.accounting.LedgerApi.SystemAccounts
import moneystack.repository.accounting.{ContactRepository, ItemRepository, TaxRateRepository}
import resourceserver.infra.CommonDatabase
import AccountingChecks.*

/**
  * Contacts, tax rates and the item catalogue.
  */
final class CatalogService(database: CommonDatabase, posting: PostingService) {

  import CatalogService.*

  def contacts(kind: Option[ContactKind]): UIO[List[Contact]] =
    database.run(ContactRepository.list(kind))

  def createContact(request: NewContact): UIO[Contact] =
    Clock.instant.flatMap { now =>
      val id = ContactId.assume(UUID.randomUUID())
      database.run(
        ContactRepository.create(
          Contact(
            id,
            request.kind,
            request.name,
            request.email,
            request.currency.getOrElse(posting.baseCurrency),
            active = true,
            now
          )
        )
      )
    }

  def setContactActive(id: ContactId, active: Boolean): UIO[Option[Contact]] =
    database.run(ContactRepository.setActive(id, active))

  def taxRates: UIO[List[TaxRate]] = database.run(TaxRateRepository.list)

  /**
    * A code taken, also by a request at the same moment, is `DuplicateCode`.
    */
  def createTaxRate(request: NewTaxRate): IO[LedgerError, TaxRate] =
    Clock.instant.flatMap { now =>
      val id = TaxRateId.assume(UUID.randomUUID())
      database
        .run(
          TaxRateRepository.create(
            TaxRate(id, request.code, request.name, request.rateBps, active = true, now)
          )
        )
        .someOrFail(LedgerError.DuplicateCode("tax rate", request.code.value))
    }

  def setTaxRateActive(id: TaxRateId, active: Boolean): UIO[Option[TaxRate]] =
    database.run(TaxRateRepository.setActive(id, active))

  def items: UIO[List[Item]] = database.run(ItemRepository.list)

  def createItem(request: NewItem): IO[LedgerError, Item] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart     = posting.chart
        val inventory = request.kind == ItemKind.Inventory
        val duplicate = LedgerError.DuplicateCode("item", request.sku.value)

        def account(id: AccountId, expected: String)(
            accountType: AccountType => Boolean
        ): R[AccountId] =
          chart.get(id) match {
            case None                                   => Left(LedgerError.UnknownAccount(id))
            case Some(a) if !accountType(a.accountType) =>
              Left(LedgerError.WrongAccountType(a.code, expected))
            case Some(_) => Right(id)
          }

        for {
          incomeAccountId <-
            account(request.incomeAccountId.getOrElse(SystemAccounts.Sales.id), "income")(
              _.root == RootType.Income
            )
          expenseAccountId <- account(
                                request.expenseAccountId.getOrElse(
                                  if (inventory) SystemAccounts.CostOfGoodsSold.id
                                  else SystemAccounts.GeneralExpenses.id
                                ),
                                if (inventory) "cost of sales or expense" else "expense or asset"
                              )(t =>
                                t.root == RootType.Expense || (!inventory && t.root == RootType.Asset)
                              )
          stock <-
            if (inventory)
              account(
                request.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id),
                "inventory"
              )(
                _ == AccountType.Inventory
              ).map(Some(_))
            else Right(None)
          item <- ItemRepository
                    .create(
                      Item(
                        ItemId.assume(UUID.randomUUID()),
                        request.sku,
                        request.name,
                        request.kind,
                        request.sellPriceMinor,
                        request.costPriceMinor,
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

  def setItemActive(id: ItemId, active: Boolean): UIO[Option[Item]] =
    database.run(ItemRepository.setActive(id, active))

}

object CatalogService {

  export CatalogApi.*
}
