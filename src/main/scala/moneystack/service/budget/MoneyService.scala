package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.money.{FxQuote, FxTable}
import moneystack.model.text.Title
import moneystack.repository.budget.{
  BudgetPlanRepository,
  CatalogRepository,
  ImportRepository,
  TransactionRepository,
  WalletRepository
}
import resourceserver.model.jose.Subject
import BudgetChecks.*

/**
  * Day-to-day money: wallets (with read-only household sharing), categories, payees, tags, exchange
  * rates, transactions with payee matching and automation rules, and CSV import/export. Owners
  * write; members of a shared wallet only read it.
  */
final class MoneyService(
    walletRepository: WalletRepository,
    catalog: CatalogRepository,
    transactionRepository: TransactionRepository,
    plans: BudgetPlanRepository,
    importRepository: ImportRepository
) {

  import MoneyService.*

  // ---- wallets ----

  /**
    * Owned wallets first, then wallets shared with the user.
    */
  def wallets(user: Subject): UIO[List[WalletView]] =
    walletRepository
      .owned(user)
      .zipWith(walletRepository.sharedWith(user))((o, s) =>
        o.map(WalletView(_, false)) ++ s.map(WalletView(_, true))
      )

  def createWallet(owner: Subject, newWallet: NewWallet): UIO[Wallet] =
    for {
      id     <- newId
      now    <- Clock.instant
      wallet <- walletRepository.create(
                  Wallet(
                    WalletId.assume(id),
                    owner,
                    newWallet.name,
                    newWallet.kind,
                    newWallet.currency,
                    newWallet.openingBalanceMinor.getOrElse(0L),
                    archived = false,
                    now
                  )
                )
      _ <- seedCategories(owner)
    } yield wallet

  private def newCategories(
      owner: Subject,
      wanted: List[(String, CategoryKind)]
  ): UIO[List[Category]] =
    ZIO.foreach(wanted)((name, categoryKind) =>
      newId.map(id =>
        Category(
          CategoryId.assume(id),
          owner,
          Title.assume(name.take(200)),
          categoryKind,
          None,
          None,
          archived = false
        )
      )
    )

  private def seedCategories(owner: Subject): UIO[Unit] =
    newCategories(owner, DefaultCategories).flatMap(catalog.ensureCategories)

  def setWalletArchived(
      owner: Subject,
      walletId: WalletId,
      archived: Boolean
  ): UIO[Option[Wallet]] =
    walletRepository.setArchived(owner, walletId, archived)

  private def ownedWallet(owner: Subject, walletId: WalletId): IO[BudgetError, Wallet] =
    walletRepository
      .owned(owner)
      .flatMap(wallets =>
        found(wallets.find(_.id == walletId), BudgetError.WalletNotFound(walletId))
      )

  /**
    * Offers the wallet to `member`, who sees it after [[acceptInvitation]]. Without that step,
    * anybody could put amounts into the reports of others.
    */
  def shareWallet(owner: Subject, walletId: WalletId, member: Subject): IO[BudgetError, Unit] =
    for {
      _   <- ownedWallet(owner, walletId)
      _   <- check(member != owner, BudgetError.Invalid("a wallet can't be shared with its owner"))
      now <- Clock.instant
      _   <- walletRepository
             .invite(owner, WalletShare(walletId, member, now))
             .flatMap(check(_, BudgetError.TooManyInvitations))
    } yield ()

  /**
    * The wallets that others offer to `user`.
    */
  def invitations(user: Subject): UIO[List[WalletInvitation]] = walletRepository.invitations(user)

  def acceptInvitation(user: Subject, walletId: WalletId): IO[BudgetError, Unit] =
    Clock.instant
      .flatMap(now => walletRepository.accept(WalletShare(walletId, user, now)))
      .flatMap(ZIO.fromEither(_))

  /**
    * The owner takes the wallet or the invitation back from `member`, or `member` leaves or
    * declines.
    */
  def unshareWallet(user: Subject, walletId: WalletId, member: Subject): IO[BudgetError, Unit] =
    if (user == member)
      walletRepository
        .unshare(walletId, user)
        .flatMap(left => check(left, BudgetError.WalletNotFound(walletId)))
    else ownedWallet(user, walletId) *> walletRepository.unshare(walletId, member).unit

  // ---- catalogue ----

  def categories(owner: Subject): UIO[List[Category]] = catalog.categories(owner)

  def createCategory(owner: Subject, newCategory: NewCategory): IO[BudgetError, Category] =
    catalog.categories(owner).flatMap { categories =>
      for {
        _ <- check(
               !categories.exists(category =>
                 category.kind == newCategory.kind && category.name == newCategory.name
               ),
               BudgetError
                 .Invalid(s"a ${newCategory.kind.key} category named ${newCategory.name} exists")
             )
        _ <- ZIO.foreachDiscard(newCategory.parentId) { pid =>
               found(categories.find(_.id == pid), BudgetError.CategoryNotFound(pid)).flatMap(p =>
                 check(
                   p.kind == newCategory.kind && p.parentId.isEmpty,
                   BudgetError.Invalid("a parent must be a top-level category of the same kind")
                 )
               )
             }
        _ <- ZIO.foreachDiscard(newCategory.parentId.flatMap(pid => categories.find(_.id == pid)))(
               p => ZIO.fromEither(TransactionDrafts.usable(p))
             )
        ownTags <- catalog.tags(owner)
        tagIds   = newCategory.defaultTags.getOrElse(Nil).distinct
        _       <- checkTagCount(tagIds)
        _       <- ZIO.foreachDiscard(tagIds)(t =>
               check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
             )
        _ <- check(
               newCategory.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")),
               BudgetError.Invalid("colour must look like #1E88E5")
             )
        id       <- newId
        category <- catalog.createCategory(
                      Category(
                        CategoryId.assume(id),
                        owner,
                        newCategory.name,
                        newCategory.kind,
                        newCategory.parentId,
                        newCategory.colour,
                        archived = false,
                        tagIds
                      )
                    )
      } yield category
    }

  def setCategoryArchived(
      owner: Subject,
      categoryId: CategoryId,
      archived: Boolean
  ): UIO[Option[Category]] =
    catalog.setCategoryArchived(owner, categoryId, archived)

  /**
    * Sets the tags new transactions in the category start with; `apply` also adds them to those
    * already in it.
    */
  def setDefaultTags(
      owner: Subject,
      categoryId: CategoryId,
      tagIds: List[TagId],
      apply: Boolean
  ): IO[BudgetError, DefaultTags] =
    for {
      _       <- checkTagCount(tagIds.distinct)
      ownTags <- catalog.tags(owner)
      _       <-
        ZIO.foreachDiscard(tagIds)(t =>
          check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
        )
      out <- catalog
               .setDefaultTags(owner, categoryId, tagIds.distinct, apply)
               .someOrFail(BudgetError.CategoryNotFound(categoryId))
    } yield DefaultTags(out._1, out._2)

  private def checkTagCount(tagIds: List[TagId]): IO[BudgetError, Unit] = check(
    tagIds.sizeIs <= Tag.MaxPerItem,
    BudgetError.Invalid(s"a category has at most ${Tag.MaxPerItem} default tags")
  )

  def payees(owner: Subject): UIO[List[Payee]] = catalog.payees(owner)

  def createPayee(owner: Subject, newPayee: NewPayee): IO[BudgetError, Payee] =
    catalog.payees(owner).zip(catalog.categories(owner)).flatMap { (payees, categories) =>
      for {
        _ <- check(
               !payees.exists(_.name == newPayee.name),
               BudgetError.Invalid(s"payee ${newPayee.name} exists")
             )
        _ <- ZIO.foreachDiscard(newPayee.defaultCategoryId)(id =>
               found(categories.find(_.id == id), BudgetError.CategoryNotFound(id))
                 .flatMap(c => ZIO.fromEither(TransactionDrafts.usable(c)))
             )
        _ <- check(
               newPayee.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
               BudgetError.Invalid("aliases must be 1-200 characters")
             )
        id    <- newId
        payee <- catalog.createPayee(
                   Payee(
                     PayeeId.assume(id),
                     owner,
                     newPayee.name,
                     newPayee.aliases.getOrElse(Nil).distinct,
                     newPayee.defaultCategoryId
                   )
                 )
      } yield payee
    }

  def tags(owner: Subject): UIO[List[Tag]] = catalog.tags(owner)

  def createTag(owner: Subject, name: Title): UIO[Tag] =
    catalog
      .tags(owner)
      .flatMap(tags =>
        tags
          .find(_.name == name)
          .fold(newId.flatMap(id => catalog.createTag(Tag(TagId.assume(id), owner, name))))(
            ZIO.succeed(_)
          )
      )

  /**
    * The most of income the tag's spending should take, as a percentage with up to 2 decimals;
    * `None` clears it.
    */
  def setTagTarget(owner: Subject, tagId: TagId, pct: Option[BigDecimal]): IO[BudgetError, Tag] =
    check(
      !pct.exists(p => p <= 0 || p > 100 || p.scale > 2),
      BudgetError.Invalid("a target is a percentage above 0, at most 100, with up to 2 decimals")
    ) *> catalog.setTagTarget(owner, tagId, pct).someOrFail(BudgetError.TagNotFound(tagId))

  def addRates(fxQuotes: List[FxQuote]): IO[BudgetError, Int] =
    check(
      !fxQuotes.exists(r => r.from == r.to || r.rate <= 0),
      BudgetError.Invalid("rates need two currencies and a positive rate")
    ) *>
      catalog.upsertRates(fxQuotes).as(fxQuotes.size)

  // ---- transactions ----

  private def accessibleWallets(user: Subject): UIO[List[Wallet]] =
    wallets(user).map(_.map(_.wallet))

  /**
    * The transactions that `filter` lets through, newest first, at most its limit.
    */
  def transactions(user: Subject, filter: Filter): IO[BudgetError, List[Transaction]] =
    for {
      wallets         <- accessibleWallets(user)
      visible          = wallets.map(_.id)
      period           = Period(filter.from, filter.to)
      transactionQuery = TransactionQuery(
                           user,
                           filter.wallet.fold(visible)(w => visible.filter(_ == w)),
                           visible,
                           period,
                           filter.category,
                           filter.search.flatMap(TransactionSearch.parse),
                           filter.tags,
                           filter.excludedTags,
                           filter.minAmountMinor,
                           filter.maxAmountMinor,
                           Nil,
                           filter.limit
                         )
      // Only limits in another currency than the wallet's need rates
      targetCurrency = filter.currency.filter(_ =>
                         filter.minAmountMinor.isDefined || filter.maxAmountMinor.isDefined
                       )
      foreign =
        targetCurrency.fold(Nil)(to =>
          wallets.filter(_.currency != to).groupMap(_.currency)(_.id).toList
        )
      fxQuotes <- catalog.rates(targetCurrency.toList ++ foreign.map(_._1))
      fxTable   = FxTable(fxQuotes)
      converted = targetCurrency.toList.flatMap(toCurrency =>
                    foreign.map((from, ids) =>
                      (
                        from,
                        ids,
                        AmountLimits(
                          fxTable,
                          from,
                          toCurrency,
                          period,
                          transactionQuery.min,
                          transactionQuery.max
                        )
                      )
                    )
                  )
      // Without a rate it is not known whether these belong in the answer
      _ <- ZIO.foreachDiscard(converted) {
             case (from, ids, None) =>
               transactionRepository
                 .exists(transactionQuery, ids)
                 .flatMap(some =>
                   check(!some, BudgetError.MissingFxRate(from, targetCurrency.getOrElse(from)))
                 )
             case _ => ZIO.unit
           }
      foundTransactions <- transactionRepository.page(
                             transactionQuery.copy(converted =
                               converted.flatMap((_, ids, limits) => limits.map(ids -> _))
                             )
                           )
    } yield foundTransactions.map(_.seenBy(user, visible.toSet))

  /**
    * What the owner has, to check a new transaction against.
    */
  private def ownedBy(
      owner: Subject,
      newTransaction: Option[NewTransaction]
  ): UIO[TransactionDrafts.OwnedEntities] =
    for {
      wallets              <- walletRepository.owned(owner)
      categories           <- catalog.categories(owner)
      payees               <- catalog.payees(owner)
      tags                 <- catalog.tags(owner)
      objectives           <- plans.objectives(owner)
      rules                <- plans.rules(owner)
      refundedTransactions <-
        transactionRepository.byIds(newTransaction.fold(Nil)(TransactionDrafts.refunded))
      // Only for a request that names some
      budgets <- if (newTransaction.exists(_.excludedBudgets.exists(_.nonEmpty)))
                   plans.budgets(owner)
                 else ZIO.succeed(Nil)
    } yield TransactionDrafts.OwnedEntities(
      wallets,
      categories,
      payees,
      tags,
      objectives,
      rules,
      refundedTransactions,
      budgets.map(_.id).toSet
    )

  def addTransaction(owner: Subject, newTransaction: NewTransaction): IO[BudgetError, Transaction] =
    for {
      id            <- newId
      now           <- Clock.instant
      ownedEntities <- ownedBy(owner, Some(newTransaction))
      transaction   <-
        ZIO.fromEither(
          TransactionDrafts
            .transaction(owner, TransactionId.assume(id), newTransaction, ownedEntities, now, None)
        )
      savedTransaction <- transactionRepository.insert(transaction)
    } yield savedTransaction

  private def findOwned(
      owner: Subject,
      transactionId: TransactionId
  ): IO[BudgetError, Transaction] =
    walletRepository
      .owned(owner)
      .zip(transactionRepository.find(transactionId))
      .flatMap((wallets, t) =>
        found(
          t.filter(t => t.ownerId == owner && wallets.exists(_.id == t.walletId)),
          BudgetError.TransactionNotFound(transactionId)
        )
      )

  /**
    * Whoever edits a transaction has looked at it, so it no longer waits for review.
    */
  def updateTransaction(
      owner: Subject,
      transactionId: TransactionId,
      newTransaction: NewTransaction
  ): IO[BudgetError, Transaction] =
    for {
      old           <- findOwned(owner, transactionId)
      now           <- Clock.instant
      ownedEntities <- ownedBy(owner, Some(newTransaction))
      transaction   <-
        ZIO.fromEither(
          TransactionDrafts
            .transaction(owner, transactionId, newTransaction, ownedEntities, now, Some(old))
        )
      savedTransaction <-
        transactionRepository
          .replace(transaction)
          .someOrFail(BudgetError.TransactionNotFound(transactionId))
    } yield savedTransaction

  /**
    * Excludes `transactionIds` from reports and budgets, or brings them back; only those in
    * `owner`'s wallets. Answers how many.
    */
  def setExcludeFromStats(
      owner: Subject,
      transactionIds: List[TransactionId],
      excluded: Boolean
  ): IO[BudgetError, Int] =
    for {
      _       <- checkBulkSize(transactionIds)
      wallets <- walletRepository.owned(owner)
      changed <- transactionRepository.setExcludeFromStats(
                   transactionIds.distinct,
                   wallets.map(_.id),
                   excluded
                 )
    } yield changed

  // ---- review ----

  private def checkBulkSize(transactionIds: List[TransactionId]): IO[BudgetError, Unit] =
    check(transactionIds.nonEmpty, BudgetError.Invalid("ids must not be empty")) *>
      check(
        transactionIds.distinct.size <= MaxBulk,
        BudgetError.Invalid(s"at most $MaxBulk transactions at once")
      )

  /**
    * What was imported or paid automatically and not looked at yet, newest first, with the
    * transfers it may be part of.
    */
  def review(owner: Subject, limit: Int): UIO[Review] =
    for {
      wallets      <- walletRepository.owned(owner)
      waiting      <- transactionRepository.awaitingReviewCount(wallets.map(_.id))
      transactions <- transactionRepository.awaitingReview(wallets.map(_.id), limit)
      near         <- if (transactions.isEmpty) ZIO.succeed(Nil)
              else
                suggestions(
                  owner,
                  wallets,
                  Period(
                    transactions.map(_.date).min.minusDays(Transfers.MaxDaysApart.toLong),
                    transactions.map(_.date).max.plusDays(Transfers.MaxDaysApart.toLong)
                  ),
                  0
                )
      byTx = near.flatMap(m => List(m.expense.id -> m, m.income.id -> m)).toMap
    } yield Review(
      waiting,
      transactions.map(t =>
        ReviewItem(
          t,
          t.kind != TransactionKind.Transfer && t.categoryId.isEmpty && t.splits.isEmpty,
          byTx.get(t.id)
        )
      )
    )

  /**
    * Answers how many of `transactionIds` were waiting.
    */
  def markReviewed(owner: Subject, transactionIds: List[TransactionId]): IO[BudgetError, Int] =
    checkBulkSize(transactionIds) *> walletRepository
      .owned(owner)
      .flatMap(wallets =>
        transactionRepository.markReviewed(transactionIds.distinct, wallets.map(_.id))
      )

  /**
    * For income, the purchases it may give money back for, and for an expense the income that may
    * be its refund: at most [[RefundMonths]] months apart, in the same currency, the likeliest
    * first. Nothing for a transfer, or for what is part of a refund already.
    */
  def refundSuggestions(
      owner: Subject,
      transactionId: TransactionId,
      limit: Int
  ): IO[BudgetError, List[Transaction]] =
    for {
      transaction <- findOwned(owner, transactionId)
      ownWallets  <- walletRepository.owned(owner)
      refunded    <- transactionRepository.refundedAmong(List(transactionId))
      currency     = ownWallets.find(_.id == transaction.walletId).map(_.currency)
      walletIds    = ownWallets.filter(w => currency.contains(w.currency)).map(_.id)
      partOfRefund = refunded.nonEmpty || transaction.refunded.nonEmpty
      (from, to)   = if (transaction.kind == TransactionKind.Income)
                     (transaction.date.minusMonths(RefundMonths), transaction.date)
                   else (transaction.date, transaction.date.plusMonths(RefundMonths))
      transactions <- if (partOfRefund || transaction.kind == TransactionKind.Transfer)
                        ZIO.succeed(Nil)
                      else
                        transactionRepository.refundMatches(transaction, walletIds, from, to, limit)
    } yield transactions

  // ---- transfers ----

  private def suggestions(
      owner: Subject,
      wallets: List[Wallet],
      period: Period,
      minScore: Int
  ): UIO[List[TransferMatch]] =
    for {
      transactions <- transactionRepository.between(wallets.map(_.id), period.from, period.to)
      refunded     <- transactionRepository.refundedAmong(transactions.map(_.id))
      rejected     <- transactionRepository.rejectedTransfers(owner, MaxRejectedKept)
      fxQuotes     <- catalog.rates(wallets.map(_.currency))
    } yield Transfers.suggest(
      transactions.filter(_.ownerId == owner),
      wallets.map(w => w.id -> w).toMap,
      FxTable(fxQuotes),
      refunded,
      rejected.map((e, i, _) => (e, i)).toSet,
      minScore
    )

  /**
    * Expenses and incomes in `period` that look like the two sides of one transfer, best first.
    */
  def transferSuggestions(
      owner: Subject,
      period: Period,
      minScore: Int,
      limit: Int
  ): UIO[List[TransferMatch]] =
    walletRepository
      .owned(owner)
      .flatMap(wallets => suggestions(owner, wallets, period, minScore))
      .map(_.take(limit))

  private def checkPairs(transferPairs: List[TransferPair]): IO[BudgetError, List[TransferPair]] =
    check(transferPairs.nonEmpty, BudgetError.Invalid("pairs must not be empty")) *>
      check(
        transferPairs.distinct.size <= MaxPairs,
        BudgetError.Invalid(s"at most $MaxPairs pairs at once")
      )
        .as(transferPairs.distinct)

  /**
    * `owner`'s own transactions among `transactionIds`, by id.
    */
  private def ownTransactions(
      owner: Subject,
      transactionIds: List[TransactionId]
  ): UIO[Map[TransactionId, Transaction]] =
    walletRepository.owned(owner).zipWith(transactionRepository.byIds(transactionIds.distinct)) {
      (wallets, transactions) =>
        val own = wallets.map(_.id).toSet
        transactions.filter(t => t.ownerId == owner && own(t.walletId)).map(t => t.id -> t).toMap
    }

  /**
    * Makes each pair one transfer: the expense becomes it and the income goes. Pairs that can't be
    * one are skipped.
    */
  def linkTransfers(
      owner: Subject,
      transferPairs: List[TransferPair]
  ): IO[BudgetError, LinkedTransfers] =
    for {
      wanted   <- checkPairs(transferPairs)
      found    <- ownTransactions(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      refunded <- transactionRepository.refundedAmong(found.keys.toList)
      done     <- ZIO.foreach(wanted) { pair =>
                val merged = for {
                  expense  <- found.get(pair.expenseId)
                  income   <- found.get(pair.incomeId)
                  transfer <- Transfers.merge(expense, income, refunded).toOption
                } yield transactionRepository.linkTransfer(expense, income, transfer)
                merged.getOrElse(ZIO.succeed(false))
              }
      linked = done.count(identity)
    } yield LinkedTransfers(linked, wanted.size - linked)

  /**
    * Says these pairs are not transfers, so they aren't suggested again; answers how many were new.
    */
  def rejectTransfers(owner: Subject, transferPairs: List[TransferPair]): IO[BudgetError, Int] =
    for {
      wanted   <- checkPairs(transferPairs)
      own      <- ownTransactions(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      now      <- Clock.instant
      rejected <- transactionRepository.rejectTransfers(
                    owner,
                    wanted
                      .filter(pair => own.contains(pair.expenseId) && own.contains(pair.incomeId))
                      .map(pair => (pair.expenseId, pair.incomeId)),
                    now
                  )
    } yield rejected

  def rejectedTransfers(owner: Subject): UIO[List[RejectedTransfer]] =
    for {
      pairs <- transactionRepository.rejectedTransfers(owner, MaxRejectedListed)
      own   <- ownTransactions(owner, pairs.flatMap((e, i, _) => List(e, i)))
    } yield pairs.flatMap((e, i, at) =>
      own.get(e).zip(own.get(i)).map((x, y) => RejectedTransfer(x, y, at))
    )

  /**
    * Lets a rejected pair be suggested again.
    */
  def restoreRejected(owner: Subject, pair: TransferPair): IO[BudgetError, Unit] =
    transactionRepository
      .restoreRejectedTransfer(owner, pair.expenseId, pair.incomeId)
      .flatMap(gone => check(gone, BudgetError.TransactionNotFound(pair.expenseId)))

  /**
    * Makes `transactionIds` transfers to `walletId` (expenses) or from it (income); with `dryRun`
    * it only counts.
    */
  def convertToTransfers(
      owner: Subject,
      transactionIds: List[TransactionId],
      walletId: WalletId,
      dryRun: Boolean
  ): IO[BudgetError, BulkTransfer] =
    for {
      _                             <- checkBulkSize(transactionIds)
      otherWallet                   <- ownedWallet(owner, walletId)
      wallets                       <- walletRepository.owned(owner)
      own                           <- ownTransactions(owner, transactionIds)
      refunded                      <- transactionRepository.refundedAmong(transactionIds.distinct)
      byId                           = wallets.map(w => w.id -> w).toMap
      (reasons, changedTransactions) =
        transactionIds.distinct.partitionMap(transactionId =>
          own
            .get(transactionId)
            .toRight(NotATransfer.NotFound)
            .flatMap(Transfers.withWallet(_, otherWallet, byId, refunded))
        )
      _ <- transactionRepository.replaceAll(changedTransactions).unless(dryRun)
    } yield BulkTransfer(
      changedTransactions.size,
      reasons.groupMapReduce(_.key)(_ => 1)(_ + _),
      !dryRun
    )

  /**
    * Moves the transaction to the trash, where it stays restorable for
    * [[TrashedTransaction.KeepDays]] days.
    */
  def deleteTransaction(owner: Subject, transactionId: TransactionId): IO[BudgetError, Unit] =
    for {
      old <- findOwned(owner, transactionId)
      now <- Clock.instant
      _   <- transactionRepository.trash(old, List(old.walletId), now)
    } yield ()

  /**
    * `owner`'s trash, newest first; anything past [[TrashedTransaction.KeepDays]] days is purged
    * first.
    */
  def trash(owner: Subject): UIO[List[TrashedTransaction]] =
    Clock.instant.flatMap(now =>
      transactionRepository.purgeTrash(
        owner,
        now.minus(java.time.Duration.ofDays(TrashedTransaction.KeepDays.toLong))
      )
    ) *>
      transactionRepository.trashed(owner)

  /**
    * Puts a trashed transaction back. A refund whose purchase is gone comes back as plain income.
    */
  def restoreTransaction(
      owner: Subject,
      transactionId: TransactionId
  ): IO[BudgetError, Transaction] =
    for {
      trashedTransaction <- transactionRepository
                              .findTrashed(owner, transactionId)
                              .someOrFail(BudgetError.TransactionNotFound(transactionId))
      transaction = trashedTransaction.transaction
      // The purchase a refund gave back may be gone for good; the refund then stays plain income.
      known            <- transactionRepository.byIds(transaction.refunded).map(_.map(_.id).toSet)
      savedTransaction <- transactionRepository
                            .restore(transaction.keepingRefundsOf(known))
                            .someOrFail(BudgetError.RestoreBlocked(transactionId))
    } yield savedTransaction

  /**
    * Deletes everything in `owner`'s trash for good; answers how much.
    */
  def emptyTrash(owner: Subject): UIO[Int] =
    Clock.instant.flatMap(now => transactionRepository.purgeTrash(owner, now.plusSeconds(1)))

  /**
    * `owner`'s CSV imports, newest first.
    */
  def imports(owner: Subject): UIO[List[ImportRecord]] = importRepository.list(owner)

  /**
    * Deletes the transactions an import added (those still there) and the import; answers how many.
    */
  def undoImport(owner: Subject, importId: ImportId): IO[BudgetError, Int] =
    importRepository.undo(owner, importId).someOrFail(BudgetError.ImportNotFound(importId))

  // ---- rules ----

  def rules(owner: Subject): UIO[List[Rule]] = plans.rules(owner)

  def createRule(owner: Subject, newRule: NewRule): IO[BudgetError, Rule] =
    for {
      _          <- ZIO.fromEither(Rules.validate(newRule.conditions, newRule.actions))
      categories <- catalog.categories(owner)
      payees     <- catalog.payees(owner)
      tags       <- catalog.tags(owner)
      _          <- ZIO.foreachDiscard(newRule.actions) {
             case Action.SetCategory(c) =>
               found(categories.find(_.id == c), BudgetError.CategoryNotFound(c)).flatMap(x =>
                 ZIO.fromEither(TransactionDrafts.usable(x))
               )
             case Action.SetPayee(p) =>
               check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
             case Action.AddTags(tagIds) =>
               ZIO.foreachDiscard(tagIds)(t =>
                 check(tags.exists(_.id == t), BudgetError.TagNotFound(t))
               )
             case Action.SetNote(_, _) | Action.ExcludeFromStats => ZIO.unit
           }
      rules <- plans.rules(owner)
      id    <- newId
      now   <- Clock.instant
      rule  <- plans.createRule(
                Rule(
                  RuleId.assume(id),
                  owner,
                  newRule.name,
                  newRule.position.getOrElse(rules.map(_.position).maxOption.fold(1)(_ + 1)),
                  enabled = true,
                  newRule.matchAll.getOrElse(true),
                  newRule.conditions,
                  newRule.actions,
                  0L,
                  now
                )
              )
    } yield rule

  def deleteRule(owner: Subject, ruleId: RuleId): IO[BudgetError, Unit] =
    plans
      .deleteRule(owner, ruleId)
      .flatMap(deleted => check(deleted, BudgetError.RuleNotFound(ruleId)))

  /**
    * What a rule would change in existing transactions; with `apply` it also saves the changes.
    */
  def runRuleOnHistory(owner: Subject, ruleId: RuleId, apply: Boolean): IO[BudgetError, RuleRun] =
    for {
      categories <- catalog.categories(owner)
      rule       <-
        plans
          .rules(owner)
          .flatMap(rules =>
            found(
              Rules.usable(rules, categories).find(_.id == ruleId),
              BudgetError.RuleNotFound(ruleId)
            )
          )
      wallets            <- walletRepository.owned(owner)
      transactions       <- transactionRepository.forWallets(wallets.map(_.id))
      holds               = Rules.matcher(rule)
      matched             = transactions.filter(t => t.ownerId == owner && holds(t))
      changedTransactions = matched.map(Rules.applyTo(rule, _)).zip(matched).collect {
                              case (after, before) if after != before => after
                            }
      _ <- (transactionRepository.replaceAll(changedTransactions) *> plans.recordMatches(
             Map(rule.id -> changedTransactions.size.toLong)
           ))
             .when(apply)
    } yield RuleRun(matched.size, changedTransactions.size, apply, changedTransactions)

  // ---- CSV ----

  def importCsv(
      owner: Subject,
      walletId: WalletId,
      csv: String,
      dryRun: Boolean
  ): IO[BudgetError, TransactionImportReport] = {
    val parsedBudgetCsv = BudgetCsv.parse(csv)
    for {
      targetWallet      <- ownedWallet(owner, walletId)
      _                 <- check(parsedBudgetCsv.errors.isEmpty, BudgetError.ImportFailed(parsedBudgetCsv.errors))
      known             <- transactionRepository.importKeys(targetWallet.id)
      freshBudgetCsvRows =
        parsedBudgetCsv.rows
          .distinctBy(_.key(targetWallet.id))
          .filterNot(r => known(r.key(targetWallet.id)))
      categories <- catalog.categories(owner)
      wanted      =
        freshBudgetCsvRows
          .flatMap(r =>
            r.category.map(
              _ -> (if (r.kind == TransactionKind.Income) CategoryKind.Income
                    else CategoryKind.Expense)
            )
          )
          .distinct
      missing = wanted.filterNot { case (n, k) =>
                  categories.exists(c => c.name.equalsIgnoreCase(n) && c.kind == k)
                }
      _             <- newCategories(owner, missing).flatMap(catalog.ensureCategories).unless(dryRun)
      ownedEntities <- ownedBy(owner, None)
      now           <- Clock.instant
      ids           <- ZIO.foreach(freshBudgetCsvRows)(r => newId.map(TransactionId.assume(_) -> r))
      // In parts, so that a file that takes too long can be given up between them
      transactions <-
        ZIO
          .foreach(ids.grouped(ImportedAtOnce).toList)(part =>
            ZIO.succeed(TransactionDrafts.imported(owner, targetWallet, part, ownedEntities, now))
          )
          .map(_.flatten)
      recordedImportRecord <-
        if (dryRun) ZIO.none
        else
          newId.flatMap(id =>
            importRepository.record(
              ImportId.assume(id),
              owner,
              targetWallet.id,
              parsedBudgetCsv.rows.size,
              transactions,
              now
            )
          )
      inserted = if (dryRun) transactions.size else recordedImportRecord.fold(0)(_.imported)
    } yield TransactionImportReport(
      parsedBudgetCsv.rows.size,
      inserted,
      parsedBudgetCsv.rows.size - inserted,
      missing.map(_._1),
      Nil,
      recordedImportRecord.map(_.id)
    )
  }

  /**
    * The transactions of all wallets that `user` can see, at most `MaxExport`. Of the categories,
    * payees and tags only those are loaded that the transactions have: people who share a wallet
    * may have many more.
    */
  def exportCsv(user: Subject, from: LocalDate, to: LocalDate): IO[BudgetError, String] =
    for {
      wallets      <- accessibleWallets(user)
      owners        = wallets.map(_.ownerId).distinct
      transactions <-
        transactionRepository
          .betweenIfWithinLimit(wallets.map(_.id), from, to, MaxExport)
          .someOrFail(
            BudgetError.Invalid("too many transactions for one file, ask for a shorter period")
          )
      categories <- catalog.categoriesAmong(owners, transactions.flatMap(_.categoryId).distinct)
      payees     <- catalog.payeesAmong(owners, transactions.flatMap(_.payeeId).distinct)
      tags       <- catalog.tagsAmong(owners, transactions.flatMap(_.allTags).distinct)
    } yield BudgetCsv.write(
      transactions.map(_.seenBy(user, wallets.map(_.id).toSet)),
      wallets.map(w => w.id -> w).toMap,
      categories.map(c => c.id -> c).toMap,
      payees.map(p => p.id -> p).toMap,
      tags.map(t => t.id -> t).toMap
    )

}

object MoneyService {

  /**
    * How long after a purchase its refund is looked for.
    */
  private val RefundMonths = 6L

  export moneystack.model.budget.MoneyApi.*

  private val ImportedAtOnce = 100

  val layer: URLayer[
    WalletRepository & CatalogRepository & TransactionRepository & BudgetPlanRepository &
      ImportRepository,
    MoneyService
  ] = ZLayer.derive[MoneyService]

}
