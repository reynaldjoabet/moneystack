package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.{Catalog, Imports, Plans, Transactions, Wallets}
import moneystack.platform.FxQuote

import zio.{Tag as _, *}

import java.time.LocalDate

import Checks.*

/**
 * Day-to-day money: wallets (with read-only household sharing), categories, payees, tags, exchange rates,
 * transactions with payee matching and automation rules, and CSV import/export. Owners write; members of a shared
 * wallet only read it. The same rules as the cats app's `MoneyService`.
 */
final class MoneyService(walletRepo: Wallets, catalog: Catalog, txRepo: Transactions, plans: Plans, importRepo: Imports) {

  import MoneyService.*

  // ---- wallets ----

  /** Owned wallets first, then wallets shared with the user. */
  def wallets(user: UserId): UIO[List[WalletView]] =
    walletRepo.owned(user).zipWith(walletRepo.sharedWith(user))((o, s) => o.map(WalletView(_, false)) ++ s.map(WalletView(_, true)))

  def createWallet(owner: UserId, b: NewWallet): UIO[Wallet] =
    for {
      id  <- uuid
      now <- Clock.instant
      w   <- walletRepo.create(
        Wallet(WalletId.assume(id), owner, b.name, b.kind, b.currency, b.openingBalanceMinor.getOrElse(0L), archived = false, now)
      )
      _ <- seedCategories(owner)
    } yield w

  private def newCategories(owner: UserId, wanted: List[(String, CategoryKind)]): UIO[List[Category]] =
    ZIO.foreach(wanted)((name, kind) =>
      uuid.map(id => Category(CategoryId.assume(id), owner, Title.assume(name.take(200)), kind, None, None, archived = false))
    )

  private def seedCategories(owner: UserId): UIO[Unit] =
    newCategories(owner, DefaultCategories).flatMap(catalog.ensureCategories)

  def setWalletArchived(owner: UserId, id: WalletId, archived: Boolean): UIO[Option[Wallet]] = walletRepo.setArchived(owner, id, archived)

  private def ownedWallet(owner: UserId, id: WalletId): IO[BudgetError, Wallet] =
    walletRepo.owned(owner).flatMap(ws => found(ws.find(_.id == id), BudgetError.WalletNotFound(id)))

  def shareWallet(owner: UserId, id: WalletId, member: UserId): IO[BudgetError, Unit] =
    for {
      _   <- ownedWallet(owner, id)
      _   <- check(member != owner, BudgetError.Invalid("a wallet can't be shared with its owner"))
      now <- Clock.instant
      _   <- walletRepo.share(WalletShare(id, member, now))
    } yield ()

  def unshareWallet(owner: UserId, id: WalletId, member: UserId): IO[BudgetError, Unit] =
    ownedWallet(owner, id) *> walletRepo.unshare(id, member).unit

  // ---- catalogue ----

  def categories(owner: UserId): UIO[List[Category]] = catalog.categories(owner)

  def createCategory(owner: UserId, b: NewCategory): IO[BudgetError, Category] =
    catalog.categories(owner).flatMap { cs =>
      for {
        _ <- check(
          !cs.exists(c => c.kind == b.kind && c.name == b.name),
          BudgetError.Invalid(s"a ${b.kind.key} category named ${b.name.value} exists")
        )
        _ <- ZIO.foreachDiscard(b.parentId) { pid =>
          found(cs.find(_.id == pid), BudgetError.CategoryNotFound(pid)).flatMap(p =>
            check(p.kind == b.kind && p.parentId.isEmpty, BudgetError.Invalid("a parent must be a top-level category of the same kind"))
          )
        }
        _  <- check(b.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")), BudgetError.Invalid("colour must look like #1E88E5"))
        id <- uuid
        c  <- catalog.createCategory(Category(CategoryId.assume(id), owner, b.name, b.kind, b.parentId, b.colour, archived = false))
      } yield c
    }

  def setCategoryArchived(owner: UserId, id: CategoryId, archived: Boolean): UIO[Option[Category]] =
    catalog.setCategoryArchived(owner, id, archived)

  def payees(owner: UserId): UIO[List[Payee]] = catalog.payees(owner)

  def createPayee(owner: UserId, b: NewPayee): IO[BudgetError, Payee] =
    catalog.payees(owner).zip(catalog.categories(owner)).flatMap { (ps, cs) =>
      for {
        _ <- check(!ps.exists(_.name == b.name), BudgetError.Invalid(s"payee ${b.name.value} exists"))
        _ <- ZIO.foreachDiscard(b.defaultCategoryId)(id => found(cs.find(_.id == id), BudgetError.CategoryNotFound(id)))
        _ <- check(
          b.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
          BudgetError.Invalid("aliases must be 1-200 characters")
        )
        id <- uuid
        p  <- catalog.createPayee(Payee(PayeeId.assume(id), owner, b.name, b.aliases.getOrElse(Nil).distinct, b.defaultCategoryId))
      } yield p
    }

  def tags(owner: UserId): UIO[List[Tag]] = catalog.tags(owner)

  def createTag(owner: UserId, name: Title): UIO[Tag] =
    catalog.tags(owner).flatMap(ts =>
      ts.find(_.name == name).fold(uuid.flatMap(id => catalog.createTag(Tag(TagId.assume(id), owner, name))))(ZIO.succeed(_))
    )

  /** The most of income the tag's spending should take, as a percentage with up to 2 decimals; `None` clears it. */
  def setTagTarget(owner: UserId, id: TagId, pct: Option[BigDecimal]): IO[BudgetError, Tag] =
    check(
      !pct.exists(p => p <= 0 || p > 100 || p.scale > 2),
      BudgetError.Invalid("a target is a percentage above 0, at most 100, with up to 2 decimals")
    ) *> catalog.setTagTarget(owner, id, pct).someOrFail(BudgetError.TagNotFound(id))

  def addRates(rs: List[FxQuote]): IO[BudgetError, Int] =
    check(!rs.exists(r => r.from == r.to || r.rate <= 0), BudgetError.Invalid("rates need two currencies and a positive rate")) *>
      catalog.upsertRates(rs).as(rs.size)

  // ---- transactions ----

  private def accessible(user: UserId): UIO[List[Wallet]] = wallets(user).map(_.map(_.wallet))

  def transactions(user: UserId, f: Filter): UIO[List[Transaction]] =
    accessible(user).flatMap { ws =>
      val ids = f.wallet.fold(ws.map(_.id))(w => ws.map(_.id).filter(_ == w))
      txRepo.between(ids, f.from, f.to).map(_.filter { t =>
        f.category.forall(c => t.categoryId.contains(c) || t.splits.exists(_.categoryId == c)) &&
        f.search.forall(q =>
          (t.title.value: String).toLowerCase.contains(q.toLowerCase) ||
            t.note.exists(n => (n.value: String).toLowerCase.contains(q.toLowerCase))
        )
      }.sortBy(t => (t.date, t.createdAt)).reverse.take(f.limit))
    }

  /** Validates a draft against the owner's data, then fills in payee, category and rule effects. */
  private def prepare(
      owner: UserId,
      id: TransactionId,
      b: NewTransaction,
      createdAt: java.time.Instant,
      existingKey: Option[String]
  ): IO[BudgetError, Transaction] =
    for {
      ws     <- walletRepo.owned(owner)
      cs     <- catalog.categories(owner)
      ps     <- catalog.payees(owner)
      ts     <- catalog.tags(owner)
      objs   <- plans.objectives(owner)
      wallet <- found(ws.find(_.id == b.walletId), BudgetError.WalletNotFound(b.walletId))
      _      <- check(b.amountMinor > 0, BudgetError.Invalid("amount must be positive"))
      splits  = b.splits.getOrElse(Nil)
      catKind = if (b.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense
      _ <- ZIO.foreachDiscard(b.categoryId.toList ++ splits.map(_.categoryId)) { cid =>
        found(cs.find(_.id == cid), BudgetError.CategoryNotFound(cid)).flatMap(c =>
          check(b.kind != TxKind.Transfer && c.kind == catKind, BudgetError.Invalid(s"category ${c.name.value} is for ${c.kind.key}"))
        )
      }
      _ <- check(
        splits.isEmpty || (splits.forall(_.amountMinor > 0) && splits.map(_.amountMinor).sum == b.amountMinor && b.categoryId.isEmpty),
        BudgetError.Invalid("splits must be positive, add up to the amount, and replace the category")
      )
      _ <- ZIO.foreachDiscard(b.payeeId)(p => check(ps.exists(_.id == p), BudgetError.PayeeNotFound(p)))
      _ <- ZIO.foreachDiscard(b.tags.getOrElse(Nil))(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
      _ <- ZIO.foreachDiscard(b.objectiveId)(o => check(objs.exists(_.id == o), BudgetError.ObjectiveNotFound(o)))
      _ <- b.kind match {
        case TxKind.Transfer =>
          for {
            toId <- found(b.toWalletId, BudgetError.Invalid("a transfer needs toWalletId"))
            to   <- found(ws.find(_.id == toId), BudgetError.WalletNotFound(toId))
            _    <- check(to.id != wallet.id, BudgetError.Invalid("a transfer needs two different wallets"))
            _    <- check(
              to.currency == wallet.currency || b.toAmountMinor.exists(_ > 0),
              BudgetError.Invalid("a transfer between currencies needs toAmountMinor")
            )
          } yield ()
        case _ =>
          check(b.toWalletId.isEmpty && b.toAmountMinor.isEmpty, BudgetError.Invalid("only transfers have a destination wallet"))
      }
      _ <- ZIO.foreachDiscard(b.refundOf) { r =>
        for {
          _    <- check(b.kind == TxKind.Income, BudgetError.Invalid("a refund is income"))
          orig <- txRepo.find(r)
          _    <- check(
            orig.exists(t => ws.exists(_.id == t.walletId) && t.kind == TxKind.Expense),
            BudgetError.Invalid("refundOf must be one of your expenses")
          )
        } yield ()
      }
      rules <- plans.rules(owner)
    } yield {
      val payee         = b.payeeId.orElse(Option.when(b.kind != TxKind.Transfer)(Payees.find(ps, b.title.value).map(_.id)).flatten)
      val (cat, source) = b.categoryId.map(_ -> CategorySource.Manual)
        .orElse(Option.when(b.kind != TxKind.Transfer && splits.isEmpty)(
          payee.flatMap(p => ps.find(_.id == p)).flatMap(_.defaultCategoryId)
            .filter(c => cs.exists(x => x.id == c && x.kind == catKind)).map(_ -> CategorySource.Payee)
        ).flatten)
        .fold[(Option[CategoryId], CategorySource)]((None, CategorySource.Unset))((c, s) => (Some(c), s))
      val draft = Transaction(
        id,
        owner,
        b.walletId,
        b.kind,
        b.amountMinor,
        b.date,
        b.title,
        b.note,
        cat,
        source,
        payee,
        b.tags.getOrElse(Nil).distinct,
        splits,
        b.toWalletId,
        b.toAmountMinor.orElse(Option.when(b.kind == TxKind.Transfer)(b.amountMinor)),
        b.refundOf,
        b.objectiveId,
        None,
        None,
        b.excludedBudgets.getOrElse(Nil).distinct,
        existingKey,
        owner,
        createdAt
      )
      // As with categories, what the author chose beats a rule.
      val ruled = Rules.run(rules, draft)._1
      ruled.copy(excludeFromStats = b.excludeFromStats.getOrElse(ruled.excludeFromStats))
    }

  def addTransaction(owner: UserId, b: NewTransaction): IO[BudgetError, Transaction] =
    for {
      id  <- uuid
      now <- Clock.instant
      t   <- prepare(owner, TransactionId.assume(id), b, now, None)
      out <- txRepo.insert(t)
    } yield out

  private def findOwned(owner: UserId, id: TransactionId): IO[BudgetError, Transaction] =
    walletRepo.owned(owner).zip(txRepo.find(id)).flatMap((ws, t) =>
      found(t.filter(t => t.ownerId == owner && ws.exists(_.id == t.walletId)), BudgetError.TransactionNotFound(id))
    )

  def updateTransaction(owner: UserId, id: TransactionId, b: NewTransaction): IO[BudgetError, Transaction] =
    for {
      old <- findOwned(owner, id)
      t   <- prepare(owner, id, b, old.createdAt, old.importKey)
      out <- txRepo.replace(
        t.copy(
          scheduleId = old.scheduleId,
          dueDate = old.dueDate,
          // Left out, an edit keeps an earlier exclusion and takes one from a rule.
          excludeFromStats = b.excludeFromStats.getOrElse(old.excludeFromStats || t.excludeFromStats)
        )
      ).someOrFail(BudgetError.TransactionNotFound(id))
    } yield out

  /** Excludes `ids` from reports and budgets, or brings them back; only those in `owner`'s wallets. Answers how many. */
  def setExcludeFromStats(owner: UserId, ids: List[TransactionId], excluded: Boolean): IO[BudgetError, Int] =
    for {
      _  <- check(ids.nonEmpty, BudgetError.Invalid("ids must not be empty"))
      _  <- check(ids.distinct.size <= MaxBulk, BudgetError.Invalid(s"at most $MaxBulk transactions at once"))
      ws <- walletRepo.owned(owner)
      n  <- txRepo.setExcludeFromStats(ids.distinct, ws.map(_.id), excluded)
    } yield n

  /** Moves the transaction to the trash, where it stays restorable for [[TrashedTransaction.KeepDays]] days. */
  def deleteTransaction(owner: UserId, id: TransactionId): IO[BudgetError, Unit] =
    for {
      old <- findOwned(owner, id)
      now <- Clock.instant
      _   <- txRepo.trash(old, List(old.walletId), now)
    } yield ()

  /** `owner`'s trash, newest first; anything past [[TrashedTransaction.KeepDays]] days is purged first. */
  def trash(owner: UserId): UIO[List[TrashedTransaction]] =
    Clock.instant.flatMap(now => txRepo.purgeTrash(owner, now.minus(java.time.Duration.ofDays(TrashedTransaction.KeepDays.toLong)))) *>
      txRepo.trashed(owner)

  /** Puts a trashed transaction back. A refund whose purchase is gone comes back as plain income. */
  def restoreTransaction(owner: UserId, id: TransactionId): IO[BudgetError, Transaction] =
    for {
      item <- txRepo.trashedOne(owner, id).someOrFail(BudgetError.TransactionNotFound(id))
      t = item.transaction
      // The purchase a refund gave back may be gone for good; the refund then stays plain income.
      refundOf <- ZIO.foreach(t.refundOf)(r => txRepo.find(r).map(_.map(_.id))).map(_.flatten)
      out      <- txRepo.restore(t.copy(refundOf = refundOf)).someOrFail(BudgetError.RestoreBlocked(id))
    } yield out

  /** Deletes everything in `owner`'s trash for good; answers how much. */
  def emptyTrash(owner: UserId): UIO[Int] = Clock.instant.flatMap(now => txRepo.purgeTrash(owner, now.plusSeconds(1)))

  /** `owner`'s CSV imports, newest first. */
  def imports(owner: UserId): UIO[List[ImportRecord]] = importRepo.list(owner)

  /** Deletes the transactions an import added (those still there) and the import; answers how many. */
  def undoImport(owner: UserId, id: ImportId): IO[BudgetError, Int] = importRepo.undo(owner, id).someOrFail(BudgetError.ImportNotFound(id))

  // ---- rules ----

  def rules(owner: UserId): UIO[List[Rule]] = plans.rules(owner)

  def createRule(owner: UserId, b: NewRule): IO[BudgetError, Rule] =
    for {
      _  <- ZIO.fromEither(Rules.validate(b.conditions, b.actions))
      cs <- catalog.categories(owner)
      ps <- catalog.payees(owner)
      ts <- catalog.tags(owner)
      _  <- ZIO.foreachDiscard(b.actions) {
        case Action.SetCategory(c) => check(cs.exists(_.id == c), BudgetError.CategoryNotFound(c))
        case Action.SetPayee(p)    => check(ps.exists(_.id == p), BudgetError.PayeeNotFound(p))
        case Action.AddTags(ids)   => ZIO.foreachDiscard(ids)(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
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

  def deleteRule(owner: UserId, id: RuleId): IO[BudgetError, Unit] =
    plans.deleteRule(owner, id).flatMap(deleted => check(deleted, BudgetError.RuleNotFound(id)))

  /** What a rule would change in existing transactions; with `apply` it also saves the changes. */
  def runRuleOnHistory(owner: UserId, id: RuleId, apply: Boolean): IO[BudgetError, RuleRun] =
    for {
      rule <- plans.rules(owner).flatMap(rs => found(rs.find(_.id == id), BudgetError.RuleNotFound(id)))
      ws   <- walletRepo.owned(owner)
      txs  <- txRepo.forWallets(ws.map(_.id))
      matched = txs.filter(t => t.ownerId == owner && Rules.matches(rule, t))
      changed = matched.map(Rules.applyTo(rule, _)).zip(matched).collect { case (after, before) if after != before => after }
      _ <- (txRepo.replaceAll(changed) *> plans.recordMatches(Map(rule.id -> changed.size.toLong))).when(apply)
    } yield RuleRun(matched.size, changed.size, apply, changed)

  // ---- CSV ----

  def importCsv(owner: UserId, wallet: WalletId, csv: String, dryRun: Boolean): IO[BudgetError, ImportReport] = {
    val parsed = BudgetCsv.parse(csv)
    for {
      w     <- ownedWallet(owner, wallet)
      _     <- check(parsed.errors.isEmpty, BudgetError.ImportFailed(parsed.errors))
      known <- txRepo.importKeys(w.id)
      fresh = parsed.rows.distinctBy(_.key(w.id)).filterNot(r => known(r.key(w.id)))
      cs <- catalog.categories(owner)
      wanted =
        fresh.flatMap(r => r.category.map(_ -> (if (r.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense))).distinct
      missing = wanted.filterNot { case (n, k) => cs.exists(c => (c.name.value: String).equalsIgnoreCase(n) && c.kind == k) }
      _     <- newCategories(owner, missing).flatMap(catalog.ensureCategories).unless(dryRun)
      cats  <- catalog.categories(owner)
      ps    <- catalog.payees(owner)
      rules <- plans.rules(owner)
      now   <- Clock.instant
      rows  <- ZIO.foreach(fresh) { r =>
        val kind  = if (r.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense
        val cat   = r.category.flatMap(n => cats.find(c => (c.name.value: String).equalsIgnoreCase(n) && c.kind == kind)).map(_.id)
        val payee = r.payee.flatMap(n => ps.find(p => (p.name.value: String).equalsIgnoreCase(n))).orElse(Payees.find(ps, r.title.value))
        uuid.map { id =>
          val t = Transaction(
            TransactionId.assume(id),
            owner,
            w.id,
            r.kind,
            r.amountMinor,
            r.date,
            r.title,
            r.note,
            cat.orElse(payee.flatMap(_.defaultCategoryId)),
            if (cat.isDefined) CategorySource.Manual
            else if (payee.flatMap(_.defaultCategoryId).isDefined) CategorySource.Payee
            else CategorySource.Unset,
            payee.map(_.id),
            Nil,
            Nil,
            None,
            None,
            None,
            None,
            None,
            None,
            Nil,
            Some(r.key(w.id)),
            owner,
            now
          )
          Rules.run(rules, t)._1
        }
      }
      recorded <-
        if (dryRun) ZIO.none
        else uuid.flatMap(id => importRepo.record(ImportId.assume(id), owner, w.id, parsed.rows.size, rows, now))
      inserted = if (dryRun) rows.size else recorded.fold(0)(_.imported)
    } yield ImportReport(parsed.rows.size, inserted, parsed.rows.size - inserted, missing.map(_._1), Nil, recorded.map(_.id))
  }

  def exportCsv(user: UserId, from: LocalDate, to: LocalDate): UIO[String] =
    for {
      ws <- accessible(user)
      owners = ws.map(_.ownerId).distinct
      txs <- txRepo.between(ws.map(_.id), from, to)
      cs  <- catalog.categoriesOf(owners)
      ps  <- catalog.payeesOf(owners)
      ts  <- catalog.tagsOf(owners)
    } yield BudgetCsv.write(
      txs,
      ws.map(w => w.id -> w).toMap,
      cs.map(c => c.id -> c).toMap,
      ps.map(p => p.id -> p).toMap,
      ts.map(t => t.id -> t).toMap
    )
}

object MoneyService {

  export moneystack.budget.api.MoneyApi.*

  val layer: URLayer[Wallets & Catalog & Transactions & Plans & Imports, MoneyService] = ZLayer.derive[MoneyService]
}
