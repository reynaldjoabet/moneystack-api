package moneystack.service.budget

import java.time.LocalDate

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.money.{FxQuote, FxTable}
import moneystack.model.text.Title
import moneystack.repository.budget.{
  CatalogRepository,
  ImportRepository,
  PlanRepository,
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
    walletRepo: WalletRepository,
    catalog: CatalogRepository,
    txRepo: TransactionRepository,
    plans: PlanRepository,
    importRepo: ImportRepository
) {

  import MoneyService.*

  // ---- wallets ----

  /**
    * Owned wallets first, then wallets shared with the user.
    */
  def wallets(user: Subject): UIO[List[WalletView]] =
    walletRepo
      .owned(user)
      .zipWith(walletRepo.sharedWith(user))((o, s) =>
        o.map(WalletView(_, false)) ++ s.map(WalletView(_, true))
      )

  def createWallet(owner: Subject, request: NewWallet): UIO[Wallet] =
    for {
      id     <- uuid
      now    <- Clock.instant
      wallet <- walletRepo.create(
                  Wallet(
                    WalletId.assume(id),
                    owner,
                    request.name,
                    request.kind,
                    request.currency,
                    request.openingBalanceMinor.getOrElse(0L),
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
    ZIO.foreach(wanted)((name, kind) =>
      uuid.map(id =>
        Category(
          CategoryId.assume(id),
          owner,
          Title.assume(name.take(200)),
          kind,
          None,
          None,
          archived = false
        )
      )
    )

  private def seedCategories(owner: Subject): UIO[Unit] =
    newCategories(owner, DefaultCategories).flatMap(catalog.ensureCategories)

  def setWalletArchived(owner: Subject, id: WalletId, archived: Boolean): UIO[Option[Wallet]] =
    walletRepo.setArchived(owner, id, archived)

  private def ownedWallet(owner: Subject, id: WalletId): IO[BudgetError, Wallet] =
    walletRepo
      .owned(owner)
      .flatMap(wallets => found(wallets.find(_.id == id), BudgetError.WalletNotFound(id)))

  /**
    * Offers the wallet to `member`, who sees it after [[acceptInvitation]]. Without that step,
    * anybody could put amounts into the reports of others.
    */
  def shareWallet(owner: Subject, id: WalletId, member: Subject): IO[BudgetError, Unit] =
    for {
      _   <- ownedWallet(owner, id)
      _   <- check(member != owner, BudgetError.Invalid("a wallet can't be shared with its owner"))
      now <- Clock.instant
      _   <- walletRepo
             .invite(owner, WalletShare(id, member, now))
             .flatMap(check(_, BudgetError.TooManyInvitations))
    } yield ()

  /**
    * The wallets that others offer to `user`.
    */
  def invitations(user: Subject): UIO[List[WalletInvitation]] = walletRepo.invitations(user)

  def acceptInvitation(user: Subject, id: WalletId): IO[BudgetError, Unit] =
    Clock.instant
      .flatMap(now => walletRepo.accept(WalletShare(id, user, now)))
      .flatMap(ZIO.fromEither(_))

  /**
    * The owner takes the wallet or the invitation back from `member`, or `member` leaves or
    * declines.
    */
  def unshareWallet(user: Subject, id: WalletId, member: Subject): IO[BudgetError, Unit] =
    if (user == member)
      walletRepo.unshare(id, user).flatMap(left => check(left, BudgetError.WalletNotFound(id)))
    else ownedWallet(user, id) *> walletRepo.unshare(id, member).unit

  // ---- catalogue ----

  def categories(owner: Subject): UIO[List[Category]] = catalog.categories(owner)

  def createCategory(owner: Subject, request: NewCategory): IO[BudgetError, Category] =
    catalog.categories(owner).flatMap { categories =>
      for {
        _ <- check(
               !categories.exists(category =>
                 category.kind == request.kind && category.name == request.name
               ),
               BudgetError.Invalid(s"a ${request.kind.key} category named ${request.name} exists")
             )
        _ <- ZIO.foreachDiscard(request.parentId) { pid =>
               found(categories.find(_.id == pid), BudgetError.CategoryNotFound(pid)).flatMap(p =>
                 check(
                   p.kind == request.kind && p.parentId.isEmpty,
                   BudgetError.Invalid("a parent must be a top-level category of the same kind")
                 )
               )
             }
        _ <- ZIO.foreachDiscard(request.parentId.flatMap(pid => categories.find(_.id == pid)))(p =>
               ZIO.fromEither(Drafts.usable(p))
             )
        ownTags <- catalog.tags(owner)
        tagIds   = request.defaultTags.getOrElse(Nil).distinct
        _       <- fewTags(tagIds)
        _       <- ZIO.foreachDiscard(tagIds)(t =>
               check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
             )
        _ <- check(
               request.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")),
               BudgetError.Invalid("colour must look like #1E88E5")
             )
        id       <- uuid
        category <- catalog.createCategory(
                      Category(
                        CategoryId.assume(id),
                        owner,
                        request.name,
                        request.kind,
                        request.parentId,
                        request.colour,
                        archived = false,
                        tagIds
                      )
                    )
      } yield category
    }

  def setCategoryArchived(
      owner: Subject,
      id: CategoryId,
      archived: Boolean
  ): UIO[Option[Category]] =
    catalog.setCategoryArchived(owner, id, archived)

  /**
    * Sets the tags new transactions in the category start with; `apply` also adds them to those
    * already in it.
    */
  def setDefaultTags(
      owner: Subject,
      id: CategoryId,
      tagIds: List[TagId],
      apply: Boolean
  ): IO[BudgetError, DefaultTags] =
    for {
      _       <- fewTags(tagIds.distinct)
      ownTags <- catalog.tags(owner)
      _       <-
        ZIO.foreachDiscard(tagIds)(t =>
          check(ownTags.exists(_.id == t), BudgetError.TagNotFound(t))
        )
      out <- catalog
               .setDefaultTags(owner, id, tagIds.distinct, apply)
               .someOrFail(BudgetError.CategoryNotFound(id))
    } yield DefaultTags(out._1, out._2)

  private def fewTags(tagIds: List[TagId]): IO[BudgetError, Unit] = check(
    tagIds.sizeIs <= Tag.MaxPerItem,
    BudgetError.Invalid(s"a category has at most ${Tag.MaxPerItem} default tags")
  )

  def payees(owner: Subject): UIO[List[Payee]] = catalog.payees(owner)

  def createPayee(owner: Subject, request: NewPayee): IO[BudgetError, Payee] =
    catalog.payees(owner).zip(catalog.categories(owner)).flatMap { (payees, categories) =>
      for {
        _ <- check(
               !payees.exists(_.name == request.name),
               BudgetError.Invalid(s"payee ${request.name} exists")
             )
        _ <- ZIO.foreachDiscard(request.defaultCategoryId)(id =>
               found(categories.find(_.id == id), BudgetError.CategoryNotFound(id))
                 .flatMap(c => ZIO.fromEither(Drafts.usable(c)))
             )
        _ <- check(
               request.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
               BudgetError.Invalid("aliases must be 1-200 characters")
             )
        id    <- uuid
        payee <- catalog.createPayee(
                   Payee(
                     PayeeId.assume(id),
                     owner,
                     request.name,
                     request.aliases.getOrElse(Nil).distinct,
                     request.defaultCategoryId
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
          .fold(uuid.flatMap(id => catalog.createTag(Tag(TagId.assume(id), owner, name))))(
            ZIO.succeed(_)
          )
      )

  /**
    * The most of income the tag's spending should take, as a percentage with up to 2 decimals;
    * `None` clears it.
    */
  def setTagTarget(owner: Subject, id: TagId, pct: Option[BigDecimal]): IO[BudgetError, Tag] =
    check(
      !pct.exists(p => p <= 0 || p > 100 || p.scale > 2),
      BudgetError.Invalid("a target is a percentage above 0, at most 100, with up to 2 decimals")
    ) *> catalog.setTagTarget(owner, id, pct).someOrFail(BudgetError.TagNotFound(id))

  def addRates(quotes: List[FxQuote]): IO[BudgetError, Int] =
    check(
      !quotes.exists(r => r.from == r.to || r.rate <= 0),
      BudgetError.Invalid("rates need two currencies and a positive rate")
    ) *>
      catalog.upsertRates(quotes).as(quotes.size)

  // ---- transactions ----

  private def accessible(user: Subject): UIO[List[Wallet]] = wallets(user).map(_.map(_.wallet))

  /**
    * The transactions that `filter` lets through, newest first, at most its limit.
    */
  def transactions(user: Subject, filter: Filter): IO[BudgetError, List[Transaction]] =
    for {
      wallets <- accessible(user)
      visible  = wallets.map(_.id)
      period   = Period(filter.from, filter.to)
      asked    = TransactionQuery(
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
      target = filter.currency.filter(_ =>
                 filter.minAmountMinor.isDefined || filter.maxAmountMinor.isDefined
               )
      foreign =
        target.fold(Nil)(to => wallets.filter(_.currency != to).groupMap(_.currency)(_.id).toList)
      rates    <- catalog.rates(target.toList ++ foreign.map(_._1))
      fx        = FxTable(rates)
      converted = target.toList.flatMap(to =>
                    foreign.map((from, ids) =>
                      (from, ids, AmountLimits(fx, from, to, period, asked.min, asked.max))
                    )
                  )
      // Without a rate it is not known whether these belong in the answer
      _ <- ZIO.foreachDiscard(converted) {
             case (from, ids, None) =>
               txRepo
                 .exists(asked, ids)
                 .flatMap(some =>
                   check(!some, BudgetError.MissingFxRate(from, target.getOrElse(from)))
                 )
             case _ => ZIO.unit
           }
      found <- txRepo.page(
                 asked.copy(converted = converted.flatMap((_, ids, limits) => limits.map(ids -> _)))
               )
    } yield found.map(_.seenBy(user, visible.toSet))

  /**
    * What the owner has, to check a new transaction against.
    */
  private def ownedBy(owner: Subject, request: Option[NewTransaction]): UIO[Drafts.Owned] =
    for {
      wallets    <- walletRepo.owned(owner)
      categories <- catalog.categories(owner)
      payees     <- catalog.payees(owner)
      tags       <- catalog.tags(owner)
      objectives <- plans.objectives(owner)
      rules      <- plans.rules(owner)
      refunded   <- txRepo.byIds(request.fold(Nil)(Drafts.refunded))
      // Only for a request that names some
      budgets <- if (request.exists(_.excludedBudgets.exists(_.nonEmpty))) plans.budgets(owner)
                 else ZIO.succeed(Nil)
    } yield Drafts.Owned(
      wallets,
      categories,
      payees,
      tags,
      objectives,
      rules,
      refunded,
      budgets.map(_.id).toSet
    )

  def addTransaction(owner: Subject, request: NewTransaction): IO[BudgetError, Transaction] =
    for {
      id          <- uuid
      now         <- Clock.instant
      has         <- ownedBy(owner, Some(request))
      transaction <-
        ZIO.fromEither(Drafts.transaction(owner, TransactionId.assume(id), request, has, now, None))
      out <- txRepo.insert(transaction)
    } yield out

  private def findOwned(owner: Subject, id: TransactionId): IO[BudgetError, Transaction] =
    walletRepo
      .owned(owner)
      .zip(txRepo.find(id))
      .flatMap((wallets, t) =>
        found(
          t.filter(t => t.ownerId == owner && wallets.exists(_.id == t.walletId)),
          BudgetError.TransactionNotFound(id)
        )
      )

  /**
    * Whoever edits a transaction has looked at it, so it no longer waits for review.
    */
  def updateTransaction(
      owner: Subject,
      id: TransactionId,
      request: NewTransaction
  ): IO[BudgetError, Transaction] =
    for {
      old         <- findOwned(owner, id)
      now         <- Clock.instant
      has         <- ownedBy(owner, Some(request))
      transaction <- ZIO.fromEither(Drafts.transaction(owner, id, request, has, now, Some(old)))
      out         <- txRepo.replace(transaction).someOrFail(BudgetError.TransactionNotFound(id))
    } yield out

  /**
    * Excludes `ids` from reports and budgets, or brings them back; only those in `owner`'s wallets.
    * Answers how many.
    */
  def setExcludeFromStats(
      owner: Subject,
      ids: List[TransactionId],
      excluded: Boolean
  ): IO[BudgetError, Int] =
    for {
      _       <- bulk(ids)
      wallets <- walletRepo.owned(owner)
      changed <- txRepo.setExcludeFromStats(ids.distinct, wallets.map(_.id), excluded)
    } yield changed

  // ---- review ----

  private def bulk(ids: List[TransactionId]): IO[BudgetError, Unit] =
    check(ids.nonEmpty, BudgetError.Invalid("ids must not be empty")) *>
      check(
        ids.distinct.size <= MaxBulk,
        BudgetError.Invalid(s"at most $MaxBulk transactions at once")
      )

  /**
    * What was imported or paid automatically and not looked at yet, newest first, with the
    * transfers it may be part of.
    */
  def review(owner: Subject, limit: Int): UIO[Review] =
    for {
      wallets <- walletRepo.owned(owner)
      waiting <- txRepo.waitingCount(wallets.map(_.id))
      items   <- txRepo.waiting(wallets.map(_.id), limit)
      near    <- if (items.isEmpty) ZIO.succeed(Nil)
              else
                suggestions(
                  owner,
                  wallets,
                  Period(
                    items.map(_.date).min.minusDays(Transfers.MaxDaysApart.toLong),
                    items.map(_.date).max.plusDays(Transfers.MaxDaysApart.toLong)
                  ),
                  0
                )
      byTx = near.flatMap(m => List(m.expense.id -> m, m.income.id -> m)).toMap
    } yield Review(
      waiting,
      items.map(t =>
        ReviewItem(
          t,
          t.kind != TxKind.Transfer && t.categoryId.isEmpty && t.splits.isEmpty,
          byTx.get(t.id)
        )
      )
    )

  /**
    * Answers how many of `ids` were waiting.
    */
  def markReviewed(owner: Subject, ids: List[TransactionId]): IO[BudgetError, Int] =
    bulk(ids) *> walletRepo
      .owned(owner)
      .flatMap(wallets => txRepo.markReviewed(ids.distinct, wallets.map(_.id)))

  // ---- transfers ----

  private def suggestions(
      owner: Subject,
      wallets: List[Wallet],
      period: Period,
      minScore: Int
  ): UIO[List[TransferMatch]] =
    for {
      transactions <- txRepo.between(wallets.map(_.id), period.from, period.to)
      refunded     <- txRepo.refundedAmong(transactions.map(_.id))
      rejected     <- txRepo.rejected(owner, MaxRejectedKept)
      rates        <- catalog.rates(wallets.map(_.currency))
    } yield Transfers.suggest(
      transactions.filter(_.ownerId == owner),
      wallets.map(w => w.id -> w).toMap,
      FxTable(rates),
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
    walletRepo
      .owned(owner)
      .flatMap(wallets => suggestions(owner, wallets, period, minScore))
      .map(_.take(limit))

  private def pairs(asked: List[TransferPair]): IO[BudgetError, List[TransferPair]] =
    check(asked.nonEmpty, BudgetError.Invalid("pairs must not be empty")) *>
      check(
        asked.distinct.size <= MaxPairs,
        BudgetError.Invalid(s"at most $MaxPairs pairs at once")
      )
        .as(asked.distinct)

  /**
    * `owner`'s own transactions among `ids`, by id.
    */
  private def mine(owner: Subject, ids: List[TransactionId]): UIO[Map[TransactionId, Transaction]] =
    walletRepo.owned(owner).zipWith(txRepo.byIds(ids.distinct)) { (wallets, transactions) =>
      val own = wallets.map(_.id).toSet
      transactions.filter(t => t.ownerId == owner && own(t.walletId)).map(t => t.id -> t).toMap
    }

  /**
    * Makes each pair one transfer: the expense becomes it and the income goes. Pairs that can't be
    * one are skipped.
    */
  def linkTransfers(owner: Subject, asked: List[TransferPair]): IO[BudgetError, LinkedTransfers] =
    for {
      wanted   <- pairs(asked)
      found    <- mine(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      refunded <- txRepo.refundedAmong(found.keys.toList)
      done     <- ZIO.foreach(wanted) { pair =>
                val merged = for {
                  expense  <- found.get(pair.expenseId)
                  income   <- found.get(pair.incomeId)
                  transfer <- Transfers.merge(expense, income, refunded).toOption
                } yield txRepo.linkTransfer(expense, income, transfer)
                merged.getOrElse(ZIO.succeed(false))
              }
      linked = done.count(identity)
    } yield LinkedTransfers(linked, wanted.size - linked)

  /**
    * Says these pairs are not transfers, so they aren't suggested again; answers how many were new.
    */
  def rejectTransfers(owner: Subject, asked: List[TransferPair]): IO[BudgetError, Int] =
    for {
      wanted   <- pairs(asked)
      own      <- mine(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      now      <- Clock.instant
      rejected <- txRepo.reject(
                    owner,
                    wanted
                      .filter(pair => own.contains(pair.expenseId) && own.contains(pair.incomeId))
                      .map(pair => (pair.expenseId, pair.incomeId)),
                    now
                  )
    } yield rejected

  def rejectedTransfers(owner: Subject): UIO[List[RejectedTransfer]] =
    for {
      pairs <- txRepo.rejected(owner, MaxRejectedListed)
      own   <- mine(owner, pairs.flatMap((e, i, _) => List(e, i)))
    } yield pairs.flatMap((e, i, at) =>
      own.get(e).zip(own.get(i)).map((x, y) => RejectedTransfer(x, y, at))
    )

  /**
    * Lets a rejected pair be suggested again.
    */
  def restoreRejected(owner: Subject, pair: TransferPair): IO[BudgetError, Unit] =
    txRepo
      .unreject(owner, pair.expenseId, pair.incomeId)
      .flatMap(gone => check(gone, BudgetError.TransactionNotFound(pair.expenseId)))

  /**
    * Makes `ids` transfers to `walletId` (expenses) or from it (income); with `dryRun` it only
    * counts.
    */
  def toTransfers(
      owner: Subject,
      ids: List[TransactionId],
      walletId: WalletId,
      dryRun: Boolean
  ): IO[BudgetError, BulkTransfer] =
    for {
      _                 <- bulk(ids)
      other             <- ownedWallet(owner, walletId)
      wallets           <- walletRepo.owned(owner)
      own               <- mine(owner, ids)
      refunded          <- txRepo.refundedAmong(ids.distinct)
      byId               = wallets.map(w => w.id -> w).toMap
      (reasons, changed) = ids.distinct.partitionMap(id =>
                             own
                               .get(id)
                               .toRight(NotATransfer.NotFound)
                               .flatMap(Transfers.withWallet(_, other, byId, refunded))
                           )
      _ <- txRepo.replaceAll(changed).unless(dryRun)
    } yield BulkTransfer(changed.size, reasons.groupMapReduce(_.key)(_ => 1)(_ + _), !dryRun)

  /**
    * Moves the transaction to the trash, where it stays restorable for
    * [[TrashedTransaction.KeepDays]] days.
    */
  def deleteTransaction(owner: Subject, id: TransactionId): IO[BudgetError, Unit] =
    for {
      old <- findOwned(owner, id)
      now <- Clock.instant
      _   <- txRepo.trash(old, List(old.walletId), now)
    } yield ()

  /**
    * `owner`'s trash, newest first; anything past [[TrashedTransaction.KeepDays]] days is purged
    * first.
    */
  def trash(owner: Subject): UIO[List[TrashedTransaction]] =
    Clock.instant.flatMap(now =>
      txRepo.purgeTrash(
        owner,
        now.minus(java.time.Duration.ofDays(TrashedTransaction.KeepDays.toLong))
      )
    ) *>
      txRepo.trashed(owner)

  /**
    * Puts a trashed transaction back. A refund whose purchase is gone comes back as plain income.
    */
  def restoreTransaction(owner: Subject, id: TransactionId): IO[BudgetError, Transaction] =
    for {
      item       <- txRepo.trashedOne(owner, id).someOrFail(BudgetError.TransactionNotFound(id))
      transaction = item.transaction
      // The purchase a refund gave back may be gone for good; the refund then stays plain income.
      known <- txRepo.byIds(transaction.refunded).map(_.map(_.id).toSet)
      out   <- txRepo
               .restore(transaction.keepingRefundsOf(known))
               .someOrFail(BudgetError.RestoreBlocked(id))
    } yield out

  /**
    * Deletes everything in `owner`'s trash for good; answers how much.
    */
  def emptyTrash(owner: Subject): UIO[Int] =
    Clock.instant.flatMap(now => txRepo.purgeTrash(owner, now.plusSeconds(1)))

  /**
    * `owner`'s CSV imports, newest first.
    */
  def imports(owner: Subject): UIO[List[ImportRecord]] = importRepo.list(owner)

  /**
    * Deletes the transactions an import added (those still there) and the import; answers how many.
    */
  def undoImport(owner: Subject, id: ImportId): IO[BudgetError, Int] =
    importRepo.undo(owner, id).someOrFail(BudgetError.ImportNotFound(id))

  // ---- rules ----

  def rules(owner: Subject): UIO[List[Rule]] = plans.rules(owner)

  def createRule(owner: Subject, request: NewRule): IO[BudgetError, Rule] =
    for {
      _          <- ZIO.fromEither(Rules.validate(request.conditions, request.actions))
      categories <- catalog.categories(owner)
      payees     <- catalog.payees(owner)
      tags       <- catalog.tags(owner)
      _          <- ZIO.foreachDiscard(request.actions) {
             case Action.SetCategory(c) =>
               found(categories.find(_.id == c), BudgetError.CategoryNotFound(c)).flatMap(x =>
                 ZIO.fromEither(Drafts.usable(x))
               )
             case Action.SetPayee(p) =>
               check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
             case Action.AddTags(ids) =>
               ZIO.foreachDiscard(ids)(t =>
                 check(tags.exists(_.id == t), BudgetError.TagNotFound(t))
               )
             case Action.SetNote(_, _) | Action.ExcludeFromStats => ZIO.unit
           }
      rules <- plans.rules(owner)
      id    <- uuid
      now   <- Clock.instant
      rule  <- plans.createRule(
                Rule(
                  RuleId.assume(id),
                  owner,
                  request.name,
                  request.position.getOrElse(rules.map(_.position).maxOption.fold(1)(_ + 1)),
                  enabled = true,
                  request.matchAll.getOrElse(true),
                  request.conditions,
                  request.actions,
                  0L,
                  now
                )
              )
    } yield rule

  def deleteRule(owner: Subject, id: RuleId): IO[BudgetError, Unit] =
    plans.deleteRule(owner, id).flatMap(deleted => check(deleted, BudgetError.RuleNotFound(id)))

  /**
    * What a rule would change in existing transactions; with `apply` it also saves the changes.
    */
  def runRuleOnHistory(owner: Subject, id: RuleId, apply: Boolean): IO[BudgetError, RuleRun] =
    for {
      categories <- catalog.categories(owner)
      rule       <-
        plans
          .rules(owner)
          .flatMap(rules =>
            found(Rules.usable(rules, categories).find(_.id == id), BudgetError.RuleNotFound(id))
          )
      wallets      <- walletRepo.owned(owner)
      transactions <- txRepo.forWallets(wallets.map(_.id))
      holds         = Rules.matcher(rule)
      matched       = transactions.filter(t => t.ownerId == owner && holds(t))
      changed       = matched.map(Rules.applyTo(rule, _)).zip(matched).collect {
                  case (after, before) if after != before => after
                }
      _ <- (txRepo.replaceAll(changed) *> plans.recordMatches(Map(rule.id -> changed.size.toLong)))
             .when(apply)
    } yield RuleRun(matched.size, changed.size, apply, changed)

  // ---- CSV ----

  def importCsv(
      owner: Subject,
      walletId: WalletId,
      csv: String,
      dryRun: Boolean
  ): IO[BudgetError, ImportReport] = {
    val parsed = BudgetCsv.parse(csv)
    for {
      target     <- ownedWallet(owner, walletId)
      _          <- check(parsed.errors.isEmpty, BudgetError.ImportFailed(parsed.errors))
      known      <- txRepo.importKeys(target.id)
      fresh       = parsed.rows.distinctBy(_.key(target.id)).filterNot(r => known(r.key(target.id)))
      categories <- catalog.categories(owner)
      wanted      =
        fresh
          .flatMap(r =>
            r.category.map(
              _ -> (if (r.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense)
            )
          )
          .distinct
      missing = wanted.filterNot { case (n, k) =>
                  categories.exists(c => c.name.equalsIgnoreCase(n) && c.kind == k)
                }
      _   <- newCategories(owner, missing).flatMap(catalog.ensureCategories).unless(dryRun)
      has <- ownedBy(owner, None)
      now <- Clock.instant
      ids <- ZIO.foreach(fresh)(r => uuid.map(TransactionId.assume(_) -> r))
      // In parts, so that a file that takes too long can be given up between them
      rows <- ZIO
                .foreach(ids.grouped(ImportedAtOnce).toList)(part =>
                  ZIO.succeed(Drafts.imported(owner, target, part, has, now))
                )
                .map(_.flatten)
      recorded <-
        if (dryRun) ZIO.none
        else
          uuid.flatMap(id =>
            importRepo.record(ImportId.assume(id), owner, target.id, parsed.rows.size, rows, now)
          )
      inserted = if (dryRun) rows.size else recorded.fold(0)(_.imported)
    } yield ImportReport(
      parsed.rows.size,
      inserted,
      parsed.rows.size - inserted,
      missing.map(_._1),
      Nil,
      recorded.map(_.id)
    )
  }

  /**
    * The transactions of all wallets that `user` can see, at most `MaxExport`. Of the categories,
    * payees and tags only those are loaded that the transactions have: people who share a wallet
    * may have many more.
    */
  def exportCsv(user: Subject, from: LocalDate, to: LocalDate): IO[BudgetError, String] =
    for {
      wallets      <- accessible(user)
      owners        = wallets.map(_.ownerId).distinct
      transactions <-
        txRepo
          .betweenWithin(wallets.map(_.id), from, to, MaxExport)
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

  export moneystack.model.budget.MoneyApi.*

  private val ImportedAtOnce = 100

  val layer: URLayer[
    WalletRepository & CatalogRepository & TransactionRepository & PlanRepository &
      ImportRepository,
    MoneyService
  ] = ZLayer.derive[MoneyService]

}
