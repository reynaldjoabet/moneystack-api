package moneystack.service.accounting

import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.CatalogApi
import moneystack.model.accounting.LedgerApi.SystemAccounts
import moneystack.repository.accounting.{ContactRepository, ItemRepository, TaxRateRepository}
import resourceserver.infra.CommonDatabase
import Steps.*

/**
  * Contacts, tax rates and the item catalogue.
  */
final class CatalogService(database: CommonDatabase, posting: Posting) {

  import CatalogService.*

  def contacts(kind: Option[ContactKind]): UIO[List[Contact]] =
    database.run(ContactRepository.list(kind))

  def createContact(b: NewContact): UIO[Contact] =
    Clock.instant.flatMap { now =>
      val id = ContactId.assume(UUID.randomUUID())
      database.run(
        ContactRepository.create(
          Contact(
            id,
            b.kind,
            b.name,
            b.email,
            b.currency.getOrElse(posting.baseCurrency),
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
  def createTaxRate(b: NewTaxRate): IO[LedgerError, TaxRate] =
    Clock.instant.flatMap { now =>
      val id = TaxRateId.assume(UUID.randomUUID())
      database
        .run(TaxRateRepository.create(TaxRate(id, b.code, b.name, b.rateBps, active = true, now)))
        .someOrFail(LedgerError.DuplicateCode("tax rate", b.code.value))
    }

  def setTaxRateActive(id: TaxRateId, active: Boolean): UIO[Option[TaxRate]] =
    database.run(TaxRateRepository.setActive(id, active))

  def items: UIO[List[Item]] = database.run(ItemRepository.list)

  def createItem(b: NewItem): IO[LedgerError, Item] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        val chart     = posting.chart
        val inventory = b.kind == ItemKind.Inventory
        val duplicate = LedgerError.DuplicateCode("item", b.sku.value)

        def account(id: AccountId, expected: String)(ok: AccountType => Boolean): R[AccountId] =
          chart.get(id) match {
            case None                          => Left(LedgerError.UnknownAccount(id))
            case Some(a) if !ok(a.accountType) =>
              Left(LedgerError.WrongAccountType(a.code, expected))
            case Some(_) => Right(id)
          }

        for {
          income <- account(b.incomeAccountId.getOrElse(SystemAccounts.Sales.id), "income")(
                      _.root == RootType.Income
                    )
          expense <- account(
                       b.expenseAccountId.getOrElse(
                         if (inventory) SystemAccounts.CostOfGoodsSold.id
                         else SystemAccounts.GeneralExpenses.id
                       ),
                       if (inventory) "cost of sales or expense" else "expense or asset"
                     )(t => t.root == RootType.Expense || (!inventory && t.root == RootType.Asset))
          stock <-
            if (inventory)
              account(b.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id), "inventory")(
                _ == AccountType.Inventory
              ).map(Some(_))
            else Right(None)
          item <- ItemRepository
                    .create(
                      Item(
                        ItemId.assume(UUID.randomUUID()),
                        b.sku,
                        b.name,
                        b.kind,
                        b.sellPriceMinor,
                        b.costPriceMinor,
                        income,
                        expense,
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
