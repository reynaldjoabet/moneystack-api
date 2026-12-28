package moneystack.model.budget

import moneystack.model.budget.MoneyApi.Filter
import moneystack.model.money.{CurrencyCode, FxTable}
import cats.syntax.all.*

/**
  * What the queries of `TransactionRepository.page` and `EntryRepository` have to answer, written
  * over lists. `BudgetQueriesSpec` compares the two.
  */
object InMemoryReports {

  def entries(
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[(TransactionId, Entry)]] = {
    val byId = txs.map(t => t.id -> t).toMap
    // A refund of an excluded purchase is left out too, so the category's spending can't go negative.
    def ofExcluded(purchase: Option[TransactionId]) =
      purchase.flatMap(byId.get).exists(_.excludeFromStats)
    def excluded(t: Transaction) = t.excludeFromStats || ofExcluded(t.refundOf)
    txs
      .filter(t => t.kind != TxKind.Transfer && !excluded(t))
      .foldLeft[Either[BudgetError, List[(TransactionId, Entry)]]](Right(Nil)) { (acc, t) =>
        val ccy           = wallets.get(t.walletId).map(_.currency).getOrElse(currency)
        def conv(x: Long) = Reports.convert(fx, x, ccy, currency, t.date)
        acc.flatMap { list =>
          (t.kind, t.refundOf) match {
            case (TxKind.Income, Some(orig)) =>
              conv(-t.amountMinor).map(a =>
                t.id -> Entry(
                  t.date,
                  t.walletId,
                  CategoryKind.Expense,
                  t.categoryId.orElse(byId.get(orig).flatMap(_.categoryId)),
                  a,
                  t.excludedBudgets,
                  t.tags
                ) :: list
              )
            case (kind, _) =>
              val ck =
                if (kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense
              def entry(k: CategoryKind, cat: Option[CategoryId], amt: Long, tags: List[TagId]) =
                conv(amt)
                  .map(a => t.id -> Entry(t.date, t.walletId, k, cat, a, t.excludedBudgets, tags))
              val parts =
                if (t.splits.isEmpty) List(entry(ck, t.categoryId, t.amountMinor, t.tags))
                else
                  t.splits.filterNot(s => ofExcluded(s.refundOf)).map { s =>
                    val tags = (t.tags ++ s.tags).distinct
                    if (s.refundOf.isDefined)
                      entry(CategoryKind.Expense, Some(s.categoryId), -s.amountMinor, tags)
                    else entry(ck, Some(s.categoryId), s.amountMinor, tags)
                  }
              parts.sequence.map(_.reverse ++ list)
          }
        }
      }
      .map(_.reverse)
  }

  /**
    * Tagged transfers as spending from the wallet they leave, for a tag analysis that counts money
    * moved to savings. Only transfers out of one of `wallets` count, so a transfer between two of
    * them counts once.
    */
  def transferEntries(
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[(TransactionId, Entry)]] =
    txs
      .filter(t => t.kind == TxKind.Transfer && t.tags.nonEmpty && !t.excludeFromStats)
      .flatMap(t => wallets.get(t.walletId).map(t -> _))
      .traverse { case (t, w) =>
        Reports
          .convert(fx, t.amountMinor, w.currency, currency, t.date)
          .map(a =>
            t.id -> Entry(
              t.date,
              t.walletId,
              CategoryKind.Expense,
              None,
              a,
              t.excludedBudgets,
              t.tags
            )
          )
      }

  /**
    * Those of `txs` that `f` lets through, newest first, at most its limit.
    */
  def select(
      f: Filter,
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable
  ): Either[BudgetError, List[Transaction]] = {
    import f.*
    val text        = search.map(_.trim.toLowerCase).filter(_.nonEmpty)
    val searchMinor = text.flatMap(BudgetCsv.amount).map(_.abs * 100)

    def found(t: Transaction) = text.forall(q =>
      t.title.toLowerCase.contains(q) || t.note.exists(_.toLowerCase.contains(q)) ||
        searchMinor.exists(a =>
          (t.amountMinor :: t.toAmountMinor.toList).exists(m => a == BigDecimal(m))
        )
    )
    def tagged(t: Transaction) = {
      val has = t.allTags
      (tags.isEmpty || has.exists(tags.contains)) && !has.exists(excludedTags.contains)
    }
    def inRange(t: Transaction): Either[BudgetError, Boolean] =
      if (minAmountMinor.isEmpty && maxAmountMinor.isEmpty) Right(true)
      else {
        val own = wallets.get(t.walletId).map(_.currency)
        (own, currency)
          .mapN((from, to) => Reports.convert(fx, t.amountMinor, from, to, t.date))
          .getOrElse(Right(t.amountMinor))
          .map(a => minAmountMinor.forall(a >= _) && maxAmountMinor.forall(a <= _))
      }
    txs
      .filter(t =>
        category.forall(c =>
          t.categoryId.contains(c) || t.splits.exists(_.categoryId == c)
        ) && tagged(t) && found(t)
      )
      .filterA(inRange)
      .map(_.sortBy(t => (t.date, t.createdAt)).reverse.take(limit))
  }

}
