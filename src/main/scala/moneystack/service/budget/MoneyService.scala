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
import Checks.*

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

  def createWallet(owner: Subject, b: NewWallet): UIO[Wallet] =
    for {
      id  <- uuid
      now <- Clock.instant
      w   <- walletRepo.create(
             Wallet(
               WalletId.assume(id),
               owner,
               b.name,
               b.kind,
               b.currency,
               b.openingBalanceMinor.getOrElse(0L),
               archived = false,
               now
             )
           )
      _ <- seedCategories(owner)
    } yield w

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
      .flatMap(ws => found(ws.find(_.id == id), BudgetError.WalletNotFound(id)))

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

  def createCategory(owner: Subject, b: NewCategory): IO[BudgetError, Category] =
    catalog.categories(owner).flatMap { cs =>
      for {
        _ <- check(
               !cs.exists(c => c.kind == b.kind && c.name == b.name),
               BudgetError.Invalid(s"a ${b.kind.key} category named ${b.name} exists")
             )
        _ <- ZIO.foreachDiscard(b.parentId) { pid =>
               found(cs.find(_.id == pid), BudgetError.CategoryNotFound(pid)).flatMap(p =>
                 check(
                   p.kind == b.kind && p.parentId.isEmpty,
                   BudgetError.Invalid("a parent must be a top-level category of the same kind")
                 )
               )
             }
        _ <- ZIO.foreachDiscard(b.parentId.flatMap(pid => cs.find(_.id == pid)))(p =>
               ZIO.fromEither(Drafts.usable(p))
             )
        ts  <- catalog.tags(owner)
        tags = b.defaultTags.getOrElse(Nil).distinct
        _   <- fewTags(tags)
        _   <- ZIO.foreachDiscard(tags)(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
        _   <- check(
               b.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")),
               BudgetError.Invalid("colour must look like #1E88E5")
             )
        id <- uuid
        c  <- catalog.createCategory(
               Category(
                 CategoryId.assume(id),
                 owner,
                 b.name,
                 b.kind,
                 b.parentId,
                 b.colour,
                 archived = false,
                 tags
               )
             )
      } yield c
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
      tags: List[TagId],
      apply: Boolean
  ): IO[BudgetError, DefaultTags] =
    for {
      _   <- fewTags(tags.distinct)
      ts  <- catalog.tags(owner)
      _   <- ZIO.foreachDiscard(tags)(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
      out <- catalog
               .setDefaultTags(owner, id, tags.distinct, apply)
               .someOrFail(BudgetError.CategoryNotFound(id))
    } yield DefaultTags(out._1, out._2)

  private def fewTags(tags: List[TagId]): IO[BudgetError, Unit] = check(
    tags.sizeIs <= Tag.MaxPerItem,
    BudgetError.Invalid(s"a category has at most ${Tag.MaxPerItem} default tags")
  )

  def payees(owner: Subject): UIO[List[Payee]] = catalog.payees(owner)

  def createPayee(owner: Subject, b: NewPayee): IO[BudgetError, Payee] =
    catalog.payees(owner).zip(catalog.categories(owner)).flatMap { (ps, cs) =>
      for {
        _ <- check(!ps.exists(_.name == b.name), BudgetError.Invalid(s"payee ${b.name} exists"))
        _ <- ZIO.foreachDiscard(b.defaultCategoryId)(id =>
               found(cs.find(_.id == id), BudgetError.CategoryNotFound(id))
                 .flatMap(c => ZIO.fromEither(Drafts.usable(c)))
             )
        _ <- check(
               b.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
               BudgetError.Invalid("aliases must be 1-200 characters")
             )
        id <- uuid
        p  <- catalog.createPayee(
               Payee(
                 PayeeId.assume(id),
                 owner,
                 b.name,
                 b.aliases.getOrElse(Nil).distinct,
                 b.defaultCategoryId
               )
             )
      } yield p
    }

  def tags(owner: Subject): UIO[List[Tag]] = catalog.tags(owner)

  def createTag(owner: Subject, name: Title): UIO[Tag] =
    catalog
      .tags(owner)
      .flatMap(ts =>
        ts.find(_.name == name)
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

  def addRates(rs: List[FxQuote]): IO[BudgetError, Int] =
    check(
      !rs.exists(r => r.from == r.to || r.rate <= 0),
      BudgetError.Invalid("rates need two currencies and a positive rate")
    ) *>
      catalog.upsertRates(rs).as(rs.size)

  // ---- transactions ----

  private def accessible(user: Subject): UIO[List[Wallet]] = wallets(user).map(_.map(_.wallet))

  /**
    * The transactions that `f` lets through, newest first, at most its limit.
    */
  def transactions(user: Subject, f: Filter): IO[BudgetError, List[Transaction]] =
    for {
      ws     <- accessible(user)
      visible = ws.map(_.id)
      period  = Period(f.from, f.to)
      asked   = TransactionQuery(
                user,
                f.wallet.fold(visible)(w => visible.filter(_ == w)),
                visible,
                period,
                f.category,
                f.search.flatMap(TransactionSearch.parse),
                f.tags,
                f.excludedTags,
                f.minAmountMinor,
                f.maxAmountMinor,
                Nil,
                f.limit
              )
      // Only limits in another currency than the wallet's need rates
      target  = f.currency.filter(_ => f.minAmountMinor.isDefined || f.maxAmountMinor.isDefined)
      foreign =
        target.fold(Nil)(to => ws.filter(_.currency != to).groupMap(_.currency)(_.id).toList)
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
      txs <- txRepo.page(
               asked.copy(converted = converted.flatMap((_, ids, limits) => limits.map(ids -> _)))
             )
    } yield txs.map(_.seenBy(user, visible.toSet))

  /**
    * What the owner has, to check a new transaction against.
    */
  private def ownedBy(owner: Subject, b: Option[NewTransaction]): UIO[Drafts.Owned] =
    for {
      ws <- walletRepo.owned(owner)
      cs <- catalog.categories(owner)
      ps <- catalog.payees(owner)
      ts <- catalog.tags(owner)
      os <- plans.objectives(owner)
      rs <- plans.rules(owner)
      bs <- txRepo.byIds(b.fold(Nil)(Drafts.refunded))
      // Only for a request that names some
      gs <- if (b.exists(_.excludedBudgets.exists(_.nonEmpty))) plans.budgets(owner)
            else ZIO.succeed(Nil)
    } yield Drafts.Owned(ws, cs, ps, ts, os, rs, bs, gs.map(_.id).toSet)

  def addTransaction(owner: Subject, b: NewTransaction): IO[BudgetError, Transaction] =
    for {
      id  <- uuid
      now <- Clock.instant
      has <- ownedBy(owner, Some(b))
      t   <- ZIO.fromEither(Drafts.transaction(owner, TransactionId.assume(id), b, has, now, None))
      out <- txRepo.insert(t)
    } yield out

  private def findOwned(owner: Subject, id: TransactionId): IO[BudgetError, Transaction] =
    walletRepo
      .owned(owner)
      .zip(txRepo.find(id))
      .flatMap((ws, t) =>
        found(
          t.filter(t => t.ownerId == owner && ws.exists(_.id == t.walletId)),
          BudgetError.TransactionNotFound(id)
        )
      )

  /**
    * Whoever edits a transaction has looked at it, so it no longer waits for review.
    */
  def updateTransaction(
      owner: Subject,
      id: TransactionId,
      b: NewTransaction
  ): IO[BudgetError, Transaction] =
    for {
      old <- findOwned(owner, id)
      now <- Clock.instant
      has <- ownedBy(owner, Some(b))
      t   <- ZIO.fromEither(Drafts.transaction(owner, id, b, has, now, Some(old)))
      out <- txRepo.replace(t).someOrFail(BudgetError.TransactionNotFound(id))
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
      _  <- bulk(ids)
      ws <- walletRepo.owned(owner)
      n  <- txRepo.setExcludeFromStats(ids.distinct, ws.map(_.id), excluded)
    } yield n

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
      ws    <- walletRepo.owned(owner)
      n     <- txRepo.waitingCount(ws.map(_.id))
      items <- txRepo.waiting(ws.map(_.id), limit)
      near  <- if (items.isEmpty) ZIO.succeed(Nil)
              else
                suggestions(
                  owner,
                  ws,
                  Period(
                    items.map(_.date).min.minusDays(Transfers.MaxDaysApart.toLong),
                    items.map(_.date).max.plusDays(Transfers.MaxDaysApart.toLong)
                  ),
                  0
                )
      byTx = near.flatMap(m => List(m.expense.id -> m, m.income.id -> m)).toMap
    } yield Review(
      n,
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
      .flatMap(ws => txRepo.markReviewed(ids.distinct, ws.map(_.id)))

  // ---- transfers ----

  private def suggestions(
      owner: Subject,
      ws: List[Wallet],
      p: Period,
      minScore: Int
  ): UIO[List[TransferMatch]] =
    for {
      txs      <- txRepo.between(ws.map(_.id), p.from, p.to)
      refunded <- txRepo.refundedAmong(txs.map(_.id))
      rejected <- txRepo.rejected(owner, MaxRejectedKept)
      rates    <- catalog.rates(ws.map(_.currency))
    } yield Transfers.suggest(
      txs.filter(_.ownerId == owner),
      ws.map(w => w.id -> w).toMap,
      FxTable(rates),
      refunded,
      rejected.map((e, i, _) => (e, i)).toSet,
      minScore
    )

  /**
    * Expenses and incomes in `p` that look like the two sides of one transfer, best first.
    */
  def transferSuggestions(
      owner: Subject,
      p: Period,
      minScore: Int,
      limit: Int
  ): UIO[List[TransferMatch]] =
    walletRepo.owned(owner).flatMap(ws => suggestions(owner, ws, p, minScore)).map(_.take(limit))

  private def pairs(ps: List[TransferPair]): IO[BudgetError, List[TransferPair]] =
    check(ps.nonEmpty, BudgetError.Invalid("pairs must not be empty")) *>
      check(ps.distinct.size <= MaxPairs, BudgetError.Invalid(s"at most $MaxPairs pairs at once"))
        .as(ps.distinct)

  /**
    * `owner`'s own transactions among `ids`, by id.
    */
  private def mine(owner: Subject, ids: List[TransactionId]): UIO[Map[TransactionId, Transaction]] =
    walletRepo.owned(owner).zipWith(txRepo.byIds(ids.distinct)) { (ws, txs) =>
      val own = ws.map(_.id).toSet
      txs.filter(t => t.ownerId == owner && own(t.walletId)).map(t => t.id -> t).toMap
    }

  /**
    * Makes each pair one transfer: the expense becomes it and the income goes. Pairs that can't be
    * one are skipped.
    */
  def linkTransfers(owner: Subject, ps: List[TransferPair]): IO[BudgetError, LinkedTransfers] =
    for {
      wanted   <- pairs(ps)
      found    <- mine(owner, wanted.flatMap(p => List(p.expenseId, p.incomeId)))
      refunded <- txRepo.refundedAmong(found.keys.toList)
      done     <- ZIO.foreach(wanted) { p =>
                val merged = for {
                  e <- found.get(p.expenseId)
                  i <- found.get(p.incomeId)
                  t <- Transfers.merge(e, i, refunded).toOption
                } yield txRepo.linkTransfer(e, i, t)
                merged.getOrElse(ZIO.succeed(false))
              }
      linked = done.count(identity)
    } yield LinkedTransfers(linked, wanted.size - linked)

  /**
    * Says these pairs are not transfers, so they aren't suggested again; answers how many were new.
    */
  def rejectTransfers(owner: Subject, ps: List[TransferPair]): IO[BudgetError, Int] =
    for {
      wanted <- pairs(ps)
      own    <- mine(owner, wanted.flatMap(p => List(p.expenseId, p.incomeId)))
      now    <- Clock.instant
      n      <- txRepo.reject(
             owner,
             wanted
               .filter(p => own.contains(p.expenseId) && own.contains(p.incomeId))
               .map(p => (p.expenseId, p.incomeId)),
             now
           )
    } yield n

  def rejectedTransfers(owner: Subject): UIO[List[RejectedTransfer]] =
    for {
      ps  <- txRepo.rejected(owner, MaxRejectedListed)
      own <- mine(owner, ps.flatMap((e, i, _) => List(e, i)))
    } yield ps.flatMap((e, i, at) =>
      own.get(e).zip(own.get(i)).map((x, y) => RejectedTransfer(x, y, at))
    )

  /**
    * Lets a rejected pair be suggested again.
    */
  def restoreRejected(owner: Subject, p: TransferPair): IO[BudgetError, Unit] =
    txRepo
      .unreject(owner, p.expenseId, p.incomeId)
      .flatMap(gone => check(gone, BudgetError.TransactionNotFound(p.expenseId)))

  /**
    * Makes `ids` transfers to `wallet` (expenses) or from it (income); with `dryRun` it only
    * counts.
    */
  def toTransfers(
      owner: Subject,
      ids: List[TransactionId],
      wallet: WalletId,
      dryRun: Boolean
  ): IO[BudgetError, BulkTransfer] =
    for {
      _                 <- bulk(ids)
      other             <- ownedWallet(owner, wallet)
      ws                <- walletRepo.owned(owner)
      own               <- mine(owner, ids)
      refunded          <- txRepo.refundedAmong(ids.distinct)
      byId               = ws.map(w => w.id -> w).toMap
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
      item <- txRepo.trashedOne(owner, id).someOrFail(BudgetError.TransactionNotFound(id))
      t     = item.transaction
      // The purchase a refund gave back may be gone for good; the refund then stays plain income.
      known <- txRepo.byIds(t.refunded).map(_.map(_.id).toSet)
      out   <- txRepo.restore(t.keepingRefundsOf(known)).someOrFail(BudgetError.RestoreBlocked(id))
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

  def createRule(owner: Subject, b: NewRule): IO[BudgetError, Rule] =
    for {
      _  <- ZIO.fromEither(Rules.validate(b.conditions, b.actions))
      cs <- catalog.categories(owner)
      ps <- catalog.payees(owner)
      ts <- catalog.tags(owner)
      _  <- ZIO.foreachDiscard(b.actions) {
             case Action.SetCategory(c) =>
               found(cs.find(_.id == c), BudgetError.CategoryNotFound(c)).flatMap(x =>
                 ZIO.fromEither(Drafts.usable(x))
               )
             case Action.SetPayee(p)  => check(ps.exists(_.id == p), BudgetError.PayeeNotFound(p))
             case Action.AddTags(ids) =>
               ZIO.foreachDiscard(ids)(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
             case Action.SetNote(_, _) | Action.ExcludeFromStats => ZIO.unit
           }
      rs   <- plans.rules(owner)
      id   <- uuid
      now  <- Clock.instant
      rule <- plans.createRule(
                Rule(
                  RuleId.assume(id),
                  owner,
                  b.name,
                  b.position.getOrElse(rs.map(_.position).maxOption.fold(1)(_ + 1)),
                  enabled = true,
                  b.matchAll.getOrElse(true),
                  b.conditions,
                  b.actions,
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
      cs   <- catalog.categories(owner)
      rule <-
        plans
          .rules(owner)
          .flatMap(rs => found(Rules.usable(rs, cs).find(_.id == id), BudgetError.RuleNotFound(id)))
      ws     <- walletRepo.owned(owner)
      txs    <- txRepo.forWallets(ws.map(_.id))
      holds   = Rules.matcher(rule)
      matched = txs.filter(t => t.ownerId == owner && holds(t))
      changed = matched.map(Rules.applyTo(rule, _)).zip(matched).collect {
                  case (after, before) if after != before => after
                }
      _ <- (txRepo.replaceAll(changed) *> plans.recordMatches(Map(rule.id -> changed.size.toLong)))
             .when(apply)
    } yield RuleRun(matched.size, changed.size, apply, changed)

  // ---- CSV ----

  def importCsv(
      owner: Subject,
      wallet: WalletId,
      csv: String,
      dryRun: Boolean
  ): IO[BudgetError, ImportReport] = {
    val parsed = BudgetCsv.parse(csv)
    for {
      w     <- ownedWallet(owner, wallet)
      _     <- check(parsed.errors.isEmpty, BudgetError.ImportFailed(parsed.errors))
      known <- txRepo.importKeys(w.id)
      fresh  = parsed.rows.distinctBy(_.key(w.id)).filterNot(r => known(r.key(w.id)))
      cs    <- catalog.categories(owner)
      wanted =
        fresh
          .flatMap(r =>
            r.category.map(
              _ -> (if (r.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense)
            )
          )
          .distinct
      missing = wanted.filterNot { case (n, k) =>
                  cs.exists(c => c.name.equalsIgnoreCase(n) && c.kind == k)
                }
      _   <- newCategories(owner, missing).flatMap(catalog.ensureCategories).unless(dryRun)
      has <- ownedBy(owner, None)
      now <- Clock.instant
      ids <- ZIO.foreach(fresh)(r => uuid.map(TransactionId.assume(_) -> r))
      // In parts, so that a file that takes too long can be given up between them
      rows <- ZIO
                .foreach(ids.grouped(ImportedAtOnce).toList)(part =>
                  ZIO.succeed(Drafts.imported(owner, w, part, has, now))
                )
                .map(_.flatten)
      recorded <-
        if (dryRun) ZIO.none
        else
          uuid.flatMap(id =>
            importRepo.record(ImportId.assume(id), owner, w.id, parsed.rows.size, rows, now)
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
      ws    <- accessible(user)
      owners = ws.map(_.ownerId).distinct
      txs   <- txRepo
               .betweenWithin(ws.map(_.id), from, to, MaxExport)
               .someOrFail(
                 BudgetError.Invalid("too many transactions for one file, ask for a shorter period")
               )
      cs <- catalog.categoriesAmong(owners, txs.flatMap(_.categoryId).distinct)
      ps <- catalog.payeesAmong(owners, txs.flatMap(_.payeeId).distinct)
      ts <- catalog.tagsAmong(owners, txs.flatMap(_.allTags).distinct)
    } yield BudgetCsv.write(
      txs.map(_.seenBy(user, ws.map(_.id).toSet)),
      ws.map(w => w.id -> w).toMap,
      cs.map(c => c.id -> c).toMap,
      ps.map(p => p.id -> p).toMap,
      ts.map(t => t.id -> t).toMap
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
