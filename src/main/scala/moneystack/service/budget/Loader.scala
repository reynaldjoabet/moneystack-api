package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.money.FxTable
import moneystack.repository.budget.{CatalogRepository, TransactionRepository, WalletRepository}
import resourceserver.model.jose.Subject

/**
  * Loads what the reading services work on: the wallets a user can see, their transactions,
  * categories and rates.
  */
final class Loader(
    wallets: WalletRepository,
    catalog: CatalogRepository,
    transactions: TransactionRepository
) {

  /**
    * The user's own wallets plus those shared with them.
    */
  def walletsOf(user: Subject): UIO[List[Wallet]] =
    wallets.owned(user).zipWith(wallets.sharedWith(user))(_ ++ _)

  private def snapshot(user: Subject, ws: List[Wallet], txs: List[Transaction]): UIO[Snapshot] =
    catalog
      .categoriesOf(ws.map(_.ownerId).appended(user).distinct)
      .zipWith(catalog.rates())((cats, rates) => Snapshot(ws, txs, cats, FxTable(rates)))

  /**
    * Everything: every transaction the user can see, with their owners' categories. Prefer a
    * narrower load.
    */
  def load(user: Subject, includeArchived: Boolean = true): UIO[Snapshot] =
    walletsOf(user).map(_.filter(w => includeArchived || !w.archived)).flatMap { ws =>
      transactions.forWallets(ws.map(_.id)).flatMap(snapshot(user, ws, _))
    }

  def moved(ws: List[Wallet], asOf: LocalDate): UIO[Map[WalletId, Long]] =
    transactions.moved(ws.map(_.id), asOf)

  def movedByDay(ws: List[Wallet], asOf: LocalDate): UIO[List[(WalletId, LocalDate, Long)]] =
    transactions.movedByDay(ws.map(_.id), asOf)

  /**
    * The days `user` recorded anything in a wallet they can see.
    */
  def loggedDays(user: Subject): UIO[Set[LocalDate]] =
    walletsOf(user).flatMap(ws => transactions.loggedDays(ws.map(_.id), user))

  /**
    * The tags `user` made.
    */
  def tags(user: Subject): UIO[List[Tag]] = catalog.tags(user)

  /**
    * As [[load]], without transactions.
    */
  def reference(user: Subject): UIO[Snapshot] = walletsOf(user).flatMap(snapshot(user, _, Nil))

  /**
    * As [[load]], for reports that only look inside `period`. A refund takes its category from the
    * transaction it refunds, which may be older than the period, so those come too. They sit
    * outside the period, so reports skip them.
    */
  def within(user: Subject, period: Period): UIO[Snapshot] =
    walletsOf(user).flatMap { ws =>
      val ids = ws.map(_.id).toSet
      for {
        txs       <- transactions.between(ws.map(_.id), period.from, period.to)
        known      = txs.map(_.id).toSet
        originals <- transactions.byIds(txs.flatMap(_.refunded).distinct.filterNot(known))
        visible    = originals.filter(t => ids(t.walletId) || t.toWalletId.exists(ids))
        snap      <- snapshot(user, ws, visible ++ txs)
      } yield snap
    }

}

object Loader {

  val layer: URLayer[WalletRepository & CatalogRepository & TransactionRepository, Loader] =
    ZLayer.derive[Loader]

}
