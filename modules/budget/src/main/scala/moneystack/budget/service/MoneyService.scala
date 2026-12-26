package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.{Catalog, Imports, Plans, Transactions, Wallets}
import moneystack.platform.{FxQuote, FxTable}

import cats.data.EitherT
import cats.effect.*
import cats.syntax.all.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/**
 * Day-to-day money: wallets (with read-only household sharing), categories,
 * payees, tags, exchange rates, transactions with payee matching and
 * automation rules, and CSV import/export. Owners write; members of a
 * shared wallet only read it.
 */
trait MoneyService[F[_]] {

  /** Owned wallets first, then wallets shared with the user. */
  def wallets(user: UserId): F[List[MoneyService.WalletView]]
  def createWallet(owner: UserId, b: MoneyService.NewWallet): F[Wallet]
  def setWalletArchived(owner: UserId, id: WalletId, archived: Boolean): F[Option[Wallet]]
  def shareWallet(owner: UserId, id: WalletId, member: UserId): F[Either[BudgetError, Unit]]
  def unshareWallet(owner: UserId, id: WalletId, member: UserId): F[Either[BudgetError, Unit]]

  def categories(owner: UserId): F[List[Category]]
  def createCategory(owner: UserId, b: MoneyService.NewCategory): F[Either[BudgetError, Category]]
  def setCategoryArchived(owner: UserId, id: CategoryId, archived: Boolean): F[Option[Category]]

  /** Sets the tags new transactions in the category start with; `apply` also adds them to those already in it. */
  def setDefaultTags(owner: UserId, id: CategoryId, tags: List[TagId], apply: Boolean): F[Either[BudgetError, MoneyService.DefaultTags]]
  def payees(owner: UserId): F[List[Payee]]
  def createPayee(owner: UserId, b: MoneyService.NewPayee): F[Either[BudgetError, Payee]]
  def tags(owner: UserId): F[List[Tag]]
  def createTag(owner: UserId, name: Title): F[Tag]

  /** The most of income the tag's spending should take, as a percentage with up to 2 decimals; `None` clears it. */
  def setTagTarget(owner: UserId, id: TagId, pct: Option[BigDecimal]): F[Either[BudgetError, Tag]]
  def addRates(rs: List[FxQuote]): F[Either[BudgetError, Int]]

  def transactions(user: UserId, filter: MoneyService.Filter): F[Either[BudgetError, List[Transaction]]]
  def addTransaction(owner: UserId, b: MoneyService.NewTransaction): F[Either[BudgetError, Transaction]]

  /** Whoever edits a transaction has looked at it, so it no longer waits for review. */
  def updateTransaction(owner: UserId, id: TransactionId, b: MoneyService.NewTransaction): F[Either[BudgetError, Transaction]]

  /** Moves the transaction to the trash, where it stays restorable for [[TrashedTransaction.KeepDays]] days. */
  def deleteTransaction(owner: UserId, id: TransactionId): F[Either[BudgetError, Unit]]

  /** `owner`'s trash, newest first; anything past [[TrashedTransaction.KeepDays]] days is purged first. */
  def trash(owner: UserId): F[List[TrashedTransaction]]

  /** Puts a trashed transaction back. A refund whose purchase is gone comes back as plain income. */
  def restoreTransaction(owner: UserId, id: TransactionId): F[Either[BudgetError, Transaction]]

  /** Deletes everything in `owner`'s trash for good; answers how much. */
  def emptyTrash(owner: UserId): F[Int]

  /** Excludes `ids` from reports and budgets, or brings them back; only those in `owner`'s wallets. Answers how many. */
  def setExcludeFromStats(owner: UserId, ids: List[TransactionId], excluded: Boolean): F[Either[BudgetError, Int]]

  /** What was imported or paid automatically and not looked at yet, newest first, with the transfers it may be part of. */
  def review(owner: UserId, limit: Int): F[MoneyService.Review]

  /** Answers how many of `ids` were waiting. */
  def markReviewed(owner: UserId, ids: List[TransactionId]): F[Either[BudgetError, Int]]

  /** Expenses and incomes in `p` that look like the two sides of one transfer, best first. */
  def transferSuggestions(owner: UserId, p: Period, minScore: Int, limit: Int): F[List[TransferMatch]]

  /** Makes each pair one transfer: the expense becomes it and the income goes. Pairs that can't be one are skipped. */
  def linkTransfers(owner: UserId, ps: List[MoneyService.TransferPair]): F[Either[BudgetError, MoneyService.LinkedTransfers]]

  /** Says these pairs are not transfers, so they aren't suggested again; answers how many were new. */
  def rejectTransfers(owner: UserId, ps: List[MoneyService.TransferPair]): F[Either[BudgetError, Int]]
  def rejectedTransfers(owner: UserId): F[List[MoneyService.RejectedTransfer]]

  /** Lets a rejected pair be suggested again. */
  def restoreRejected(owner: UserId, p: MoneyService.TransferPair): F[Either[BudgetError, Unit]]

  /** Makes `ids` transfers to `wallet` (expenses) or from it (income); with `dryRun` it only counts. */
  def toTransfers(
      owner: UserId,
      ids: List[TransactionId],
      wallet: WalletId,
      dryRun: Boolean
  ): F[Either[BudgetError, MoneyService.BulkTransfer]]

  def rules(owner: UserId): F[List[Rule]]
  def createRule(owner: UserId, b: MoneyService.NewRule): F[Either[BudgetError, Rule]]
  def deleteRule(owner: UserId, id: RuleId): F[Either[BudgetError, Unit]]

  /** What a rule would change in existing transactions; with `apply` it also saves the changes. */
  def runRuleOnHistory(owner: UserId, id: RuleId, apply: Boolean): F[Either[BudgetError, MoneyService.RuleRun]]

  def importCsv(owner: UserId, wallet: WalletId, csv: String, dryRun: Boolean): F[Either[BudgetError, MoneyService.ImportReport]]
  def exportCsv(user: UserId, from: LocalDate, to: LocalDate): F[String]

  /** `owner`'s CSV imports, newest first. */
  def imports(owner: UserId): F[List[ImportRecord]]

  /** Deletes the transactions an import added (those still there) and the import; answers how many. */
  def undoImport(owner: UserId, id: ImportId): F[Either[BudgetError, Int]]
}

object MoneyService {

  export moneystack.budget.api.MoneyApi.*

  def make[F[_]: Async](
      walletRepo: Wallets[F],
      catalog: Catalog[F],
      txRepo: Transactions[F],
      plans: Plans[F],
      importRepo: Imports[F]
  ): MoneyService[F] =
    new MoneyService[F] {

      private type R[A] = EitherT[F, BudgetError, A]
      private def lift[A](fa: F[A]): R[A]                          = EitherT.liftF(fa)
      private def check(ok: Boolean, err: => BudgetError): R[Unit] = EitherT.cond[F](ok, (), err)
      private def uuid                                             = Async[F].delay(UUID.randomUUID())

      // ---- wallets ----

      def wallets(user: UserId): F[List[WalletView]] =
        (walletRepo.owned(user), walletRepo.sharedWith(user)).mapN((o, s) => o.map(WalletView(_, false)) ++ s.map(WalletView(_, true)))

      def createWallet(owner: UserId, b: NewWallet): F[Wallet] =
        for {
          id  <- uuid
          now <- Async[F].delay(Instant.now())
          w   <- walletRepo.create(Wallet(
            WalletId.assume(id),
            owner,
            b.name,
            b.kind,
            b.currency,
            b.openingBalanceMinor.getOrElse(0L),
            archived = false,
            now
          ))
          _ <- seedCategories(owner)
        } yield w

      private def seedCategories(owner: UserId): F[Unit] =
        DefaultCategories.traverse_ { case (name, kind) =>
          uuid.flatMap(id =>
            catalog.ensureCategory(Category(CategoryId.assume(id), owner, Title.assume(name), kind, None, None, archived = false))
          )
        }

      def setWalletArchived(owner: UserId, id: WalletId, archived: Boolean): F[Option[Wallet]] = walletRepo.setArchived(owner, id, archived)

      private def ownedWallet(owner: UserId, id: WalletId): R[Wallet] =
        EitherT(walletRepo.owned(owner).map(_.find(_.id == id).toRight(BudgetError.WalletNotFound(id))))

      def shareWallet(owner: UserId, id: WalletId, member: UserId): F[Either[BudgetError, Unit]] =
        (for {
          _   <- ownedWallet(owner, id)
          _   <- check(member != owner, BudgetError.Invalid("a wallet can't be shared with its owner"))
          now <- lift(Async[F].delay(Instant.now()))
          _   <- lift(walletRepo.share(WalletShare(id, member, now)))
        } yield ()).value

      def unshareWallet(owner: UserId, id: WalletId, member: UserId): F[Either[BudgetError, Unit]] =
        (ownedWallet(owner, id) *> lift(walletRepo.unshare(id, member)).void).value

      // ---- catalogue ----

      def categories(owner: UserId): F[List[Category]] = catalog.categories(owner)

      def createCategory(owner: UserId, b: NewCategory): F[Either[BudgetError, Category]] =
        (catalog.categories(owner), catalog.tags(owner)).tupled.flatMap { (cs, ts) =>
          val tags    = b.defaultTags.getOrElse(Nil).distinct
          val checked = for {
            _ <- Either.cond(
              !cs.exists(c => c.kind == b.kind && c.name == b.name),
              (),
              BudgetError.Invalid(s"a ${b.kind.key} category named ${b.name} exists")
            )
            _ <- b.parentId.traverse_ { pid =>
              cs.find(_.id == pid).toRight(BudgetError.CategoryNotFound(pid)).flatMap { p =>
                Either.cond(
                  p.kind == b.kind && p.parentId.isEmpty,
                  (),
                  BudgetError.Invalid("a parent must be a top-level category of the same kind")
                ) *> Drafts.usable(p)
              }
            }
            _ <- tags.traverse_(t => Either.cond(ts.exists(_.id == t), (), BudgetError.TagNotFound(t)))
            _ <- Either.cond(b.colour.forall(_.matches("^#[0-9A-Fa-f]{6}$")), (), BudgetError.Invalid("colour must look like #1E88E5"))
          } yield ()
          checked.traverse(_ =>
            uuid.flatMap(id =>
              catalog.createCategory(Category(CategoryId.assume(id), owner, b.name, b.kind, b.parentId, b.colour, archived = false, tags))
            )
          )
        }

      def setCategoryArchived(owner: UserId, id: CategoryId, archived: Boolean): F[Option[Category]] =
        catalog.setCategoryArchived(owner, id, archived)

      def setDefaultTags(owner: UserId, id: CategoryId, tags: List[TagId], apply: Boolean): F[Either[BudgetError, DefaultTags]] =
        (for {
          ts  <- lift(catalog.tags(owner))
          _   <- tags.traverse_(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
          out <- EitherT.fromOptionF(catalog.setDefaultTags(owner, id, tags.distinct, apply), BudgetError.CategoryNotFound(id): BudgetError)
        } yield DefaultTags(out._1, out._2)).value

      def payees(owner: UserId): F[List[Payee]] = catalog.payees(owner)

      def createPayee(owner: UserId, b: NewPayee): F[Either[BudgetError, Payee]] =
        (catalog.payees(owner), catalog.categories(owner)).tupled.flatMap { case (ps, cs) =>
          val checked = for {
            _ <- Either.cond(!ps.exists(_.name == b.name), (), BudgetError.Invalid(s"payee ${b.name} exists"))
            _ <-
              b.defaultCategoryId.traverse_(id => cs.find(_.id == id).toRight(BudgetError.CategoryNotFound(id)).flatMap(Drafts.usable(_)))
            _ <- Either.cond(
              b.aliases.forall(_.forall(a => a.trim.nonEmpty && a.length <= 200)),
              (),
              BudgetError.Invalid("aliases must be 1-200 characters")
            )
          } yield ()
          checked.traverse(_ =>
            uuid.flatMap(id =>
              catalog.createPayee(Payee(PayeeId.assume(id), owner, b.name, b.aliases.getOrElse(Nil).distinct, b.defaultCategoryId))
            )
          )
        }

      def tags(owner: UserId): F[List[Tag]] = catalog.tags(owner)

      def createTag(owner: UserId, name: Title): F[Tag] =
        catalog.tags(owner).flatMap(ts =>
          ts.find(_.name == name).fold(uuid.flatMap(id => catalog.createTag(Tag(TagId.assume(id), owner, name))))(Async[F].pure)
        )

      def setTagTarget(owner: UserId, id: TagId, pct: Option[BigDecimal]): F[Either[BudgetError, Tag]] =
        if (pct.exists(p => p <= 0 || p > 100 || p.scale > 2))
          Async[F].pure(Left(BudgetError.Invalid("a target is a percentage above 0, at most 100, with up to 2 decimals")))
        else catalog.setTagTarget(owner, id, pct).map(_.toRight(BudgetError.TagNotFound(id)))

      def addRates(rs: List[FxQuote]): F[Either[BudgetError, Int]] =
        if (rs.exists(r => r.from == r.to || r.rate <= 0))
          Async[F].pure(Left(BudgetError.Invalid("rates need two currencies and a positive rate")))
        else catalog.upsertRates(rs).as(Right(rs.size))

      // ---- transactions ----

      private def accessible(user: UserId): F[List[Wallet]] = wallets(user).map(_.map(_.wallet))

      def transactions(user: UserId, f: Filter): F[Either[BudgetError, List[Transaction]]] =
        for {
          ws  <- accessible(user)
          txs <- txRepo.between(f.wallet.fold(ws.map(_.id))(w => ws.map(_.id).filter(_ == w)), f.from, f.to)
          // Rates are only needed to compare amounts in one currency.
          rates <- if (f.currency.isDefined) catalog.rates() else Async[F].pure(Nil)
        } yield f.select(txs, ws.map(w => w.id -> w).toMap, FxTable(rates))

      /** What the owner has, to check a new transaction against. */
      private def ownedBy(owner: UserId, purchases: List[TransactionId]): F[Drafts.Owned] =
        (
          walletRepo.owned(owner),
          catalog.categories(owner),
          catalog.payees(owner),
          catalog.tags(owner),
          plans.objectives(owner),
          plans.rules(owner),
          txRepo.byIds(purchases)
        ).mapN(Drafts.Owned.apply)

      private def now: F[Instant] = Async[F].delay(Instant.now())

      def addTransaction(owner: UserId, b: NewTransaction): F[Either[BudgetError, Transaction]] =
        (for {
          id  <- lift(uuid)
          at  <- lift(now)
          has <- lift(ownedBy(owner, Drafts.refunded(b)))
          t   <- EitherT.fromEither[F](Drafts.transaction(owner, TransactionId.assume(id), b, has, at, None))
          out <- lift(txRepo.insert(t))
        } yield out).value

      private def findOwned(owner: UserId, id: TransactionId): R[Transaction] =
        EitherT((walletRepo.owned(owner), txRepo.find(id)).mapN { (ws, found) =>
          found.filter(t => t.ownerId == owner && ws.exists(_.id == t.walletId)).toRight(BudgetError.TransactionNotFound(id))
        })

      def updateTransaction(owner: UserId, id: TransactionId, b: NewTransaction): F[Either[BudgetError, Transaction]] =
        (for {
          old <- findOwned(owner, id)
          at  <- lift(now)
          has <- lift(ownedBy(owner, Drafts.refunded(b)))
          t   <- EitherT.fromEither[F](Drafts.transaction(owner, id, b, has, at, Some(old)))
          out <- EitherT.fromOptionF(txRepo.replace(t), BudgetError.TransactionNotFound(id): BudgetError)
        } yield out).value

      // ---- review ----

      private def bulk(ids: List[TransactionId]): R[Unit] =
        check(ids.nonEmpty, BudgetError.Invalid("ids must not be empty")) *>
          check(ids.distinct.size <= MaxBulk, BudgetError.Invalid(s"at most $MaxBulk transactions at once"))

      def review(owner: UserId, limit: Int): F[Review] =
        for {
          ws    <- walletRepo.owned(owner)
          n     <- txRepo.waitingCount(ws.map(_.id))
          items <- txRepo.waiting(ws.map(_.id), limit)
          apart = Transfers.MaxDaysApart.toLong
          near <-
            if (items.isEmpty) Async[F].pure(Nil)
            else suggestions(owner, ws, Period(items.map(_.date).min.minusDays(apart), items.map(_.date).max.plusDays(apart)), 0)
          byTx = near.flatMap(m => List(m.expense.id -> m, m.income.id -> m)).toMap
        } yield Review(
          n,
          items.map(t => ReviewItem(t, t.kind != TxKind.Transfer && t.categoryId.isEmpty && t.splits.isEmpty, byTx.get(t.id)))
        )

      def markReviewed(owner: UserId, ids: List[TransactionId]): F[Either[BudgetError, Int]] =
        (bulk(ids) *> lift(walletRepo.owned(owner).flatMap(ws => txRepo.markReviewed(ids.distinct, ws.map(_.id))))).value

      // ---- transfers ----

      private def suggestions(owner: UserId, ws: List[Wallet], p: Period, minScore: Int): F[List[TransferMatch]] =
        for {
          txs      <- txRepo.between(ws.map(_.id), p.from, p.to)
          refunded <- txRepo.refundedAmong(txs.map(_.id))
          rejected <- txRepo.rejected(owner, MaxRejectedKept)
          rates    <- catalog.rates()
        } yield Transfers.suggest(
          txs.filter(_.ownerId == owner),
          ws.map(w => w.id -> w).toMap,
          FxTable(rates),
          refunded,
          rejected.map((e, i, _) => (e, i)).toSet,
          minScore
        )

      def transferSuggestions(owner: UserId, p: Period, minScore: Int, limit: Int): F[List[TransferMatch]] =
        walletRepo.owned(owner).flatMap(ws => suggestions(owner, ws, p, minScore)).map(_.take(limit))

      private def pairs(ps: List[TransferPair]): R[List[TransferPair]] =
        check(ps.nonEmpty, BudgetError.Invalid("pairs must not be empty")) *>
          check(ps.distinct.size <= MaxPairs, BudgetError.Invalid(s"at most $MaxPairs pairs at once")).as(ps.distinct)

      /** `owner`'s own transactions among `ids`, by id. */
      private def mine(owner: UserId, ids: List[TransactionId]): F[Map[TransactionId, Transaction]] =
        (walletRepo.owned(owner), txRepo.byIds(ids.distinct)).mapN { (ws, txs) =>
          val own = ws.map(_.id).toSet
          txs.filter(t => t.ownerId == owner && own(t.walletId)).map(t => t.id -> t).toMap
        }

      def linkTransfers(owner: UserId, ps: List[TransferPair]): F[Either[BudgetError, LinkedTransfers]] =
        (for {
          wanted   <- pairs(ps)
          found    <- lift(mine(owner, wanted.flatMap(p => List(p.expenseId, p.incomeId))))
          refunded <- lift(txRepo.refundedAmong(found.keys.toList))
          done     <- lift(wanted.traverse { p =>
            val merged = for {
              e <- found.get(p.expenseId)
              i <- found.get(p.incomeId)
              t <- Transfers.merge(e, i, refunded).toOption
            } yield txRepo.linkTransfer(e, i, t)
            merged.getOrElse(Async[F].pure(false))
          })
          linked = done.count(identity)
        } yield LinkedTransfers(linked, wanted.size - linked)).value

      def rejectTransfers(owner: UserId, ps: List[TransferPair]): F[Either[BudgetError, Int]] =
        (for {
          wanted <- pairs(ps)
          own    <- lift(mine(owner, wanted.flatMap(p => List(p.expenseId, p.incomeId))))
          at     <- lift(now)
          valid = wanted.filter(p => own.contains(p.expenseId) && own.contains(p.incomeId)).map(p => (p.expenseId, p.incomeId))
          n <- lift(txRepo.reject(owner, valid, at))
        } yield n).value

      def rejectedTransfers(owner: UserId): F[List[RejectedTransfer]] =
        for {
          ps  <- txRepo.rejected(owner, MaxRejectedListed)
          own <- mine(owner, ps.flatMap((e, i, _) => List(e, i)))
        } yield ps.flatMap((e, i, at) => (own.get(e), own.get(i)).mapN((x, y) => RejectedTransfer(x, y, at)))

      def restoreRejected(owner: UserId, p: TransferPair): F[Either[BudgetError, Unit]] =
        txRepo.unreject(owner, p.expenseId, p.incomeId).map(gone => Either.cond(gone, (), BudgetError.TransactionNotFound(p.expenseId)))

      def toTransfers(owner: UserId, ids: List[TransactionId], wallet: WalletId, dryRun: Boolean): F[Either[BudgetError, BulkTransfer]] =
        (for {
          _        <- bulk(ids)
          other    <- ownedWallet(owner, wallet)
          ws       <- lift(walletRepo.owned(owner))
          own      <- lift(mine(owner, ids))
          refunded <- lift(txRepo.refundedAmong(ids.distinct))
          byId               = ws.map(w => w.id -> w).toMap
          (reasons, changed) = ids.distinct.partitionMap(id =>
            own.get(id).toRight(NotATransfer.NotFound).flatMap(Transfers.withWallet(_, other, byId, refunded))
          )
          _ <- lift(if (dryRun) Async[F].unit else txRepo.replaceAll(changed))
        } yield BulkTransfer(changed.size, reasons.groupMapReduce(_.key)(_ => 1)(_ + _), !dryRun)).value

      def setExcludeFromStats(owner: UserId, ids: List[TransactionId], excluded: Boolean): F[Either[BudgetError, Int]] =
        (for {
          _  <- bulk(ids)
          ws <- lift(walletRepo.owned(owner))
          n  <- lift(txRepo.setExcludeFromStats(ids.distinct, ws.map(_.id), excluded))
        } yield n).value

      def deleteTransaction(owner: UserId, id: TransactionId): F[Either[BudgetError, Unit]] =
        (for {
          old <- findOwned(owner, id)
          now <- lift(Async[F].delay(Instant.now()))
          _   <- lift(txRepo.trash(old, List(old.walletId), now))
        } yield ()).value

      def trash(owner: UserId): F[List[TrashedTransaction]] =
        Async[F].delay(Instant.now()).flatMap(now =>
          txRepo.purgeTrash(owner, now.minus(java.time.Duration.ofDays(TrashedTransaction.KeepDays.toLong)))
        ) *> txRepo.trashed(owner)

      def restoreTransaction(owner: UserId, id: TransactionId): F[Either[BudgetError, Transaction]] =
        (for {
          item <- EitherT.fromOptionF(txRepo.trashedOne(owner, id), BudgetError.TransactionNotFound(id): BudgetError)
          t = item.transaction
          // The purchase a refund gave back may be gone for good; the refund then stays plain income.
          known <- lift(txRepo.byIds(t.refunded).map(_.map(_.id).toSet))
          out   <- EitherT.fromOptionF(txRepo.restore(t.keepingRefundsOf(known)), BudgetError.RestoreBlocked(id): BudgetError)
        } yield out).value

      def emptyTrash(owner: UserId): F[Int] =
        Async[F].delay(Instant.now()).flatMap(now => txRepo.purgeTrash(owner, now.plusSeconds(1)))

      def imports(owner: UserId): F[List[ImportRecord]] = importRepo.list(owner)

      def undoImport(owner: UserId, id: ImportId): F[Either[BudgetError, Int]] =
        importRepo.undo(owner, id).map(_.toRight(BudgetError.ImportNotFound(id)))

      // ---- rules ----

      def rules(owner: UserId): F[List[Rule]] = plans.rules(owner)

      def createRule(owner: UserId, b: NewRule): F[Either[BudgetError, Rule]] =
        (for {
          _  <- EitherT.fromEither[F](Rules.validate(b.conditions, b.actions))
          cs <- lift(catalog.categories(owner))
          ps <- lift(catalog.payees(owner))
          ts <- lift(catalog.tags(owner))
          _  <- b.actions.traverse_ {
            case Action.SetCategory(c) =>
              EitherT.fromEither[F](cs.find(_.id == c).toRight(BudgetError.CategoryNotFound(c)).flatMap(Drafts.usable(_)))
            case Action.SetPayee(p)  => check(ps.exists(_.id == p), BudgetError.PayeeNotFound(p))
            case Action.AddTags(ids) => ids.traverse_(t => check(ts.exists(_.id == t), BudgetError.TagNotFound(t)))
            case Action.SetNote(_, _) | Action.ExcludeFromStats => EitherT.rightT[F, BudgetError](())
          }
          rs   <- lift(plans.rules(owner))
          id   <- lift(uuid)
          now  <- lift(Async[F].delay(Instant.now()))
          rule <- lift(plans.createRule(Rule(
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
          )))
        } yield rule).value

      def deleteRule(owner: UserId, id: RuleId): F[Either[BudgetError, Unit]] =
        plans.deleteRule(owner, id).map(found => Either.cond(found, (), BudgetError.RuleNotFound(id)))

      def runRuleOnHistory(owner: UserId, id: RuleId, apply: Boolean): F[Either[BudgetError, RuleRun]] =
        (for {
          cs   <- lift(catalog.categories(owner))
          rule <- EitherT(plans.rules(owner).map(rs => Rules.usable(rs, cs).find(_.id == id).toRight(BudgetError.RuleNotFound(id))))
          ws   <- lift(walletRepo.owned(owner))
          txs  <- lift(txRepo.forWallets(ws.map(_.id)))
          matched = txs.filter(t => t.ownerId == owner && Rules.matches(rule, t))
          changed = matched.map(Rules.applyTo(rule, _)).zip(matched).collect { case (after, before) if after != before => after }
          _ <- if (apply) lift(txRepo.replaceAll(changed) *> plans.recordMatches(rule.id, changed.size.toLong))
          else EitherT.rightT[F, BudgetError](())
        } yield RuleRun(matched.size, changed.size, apply, changed)).value

      // ---- CSV ----

      def importCsv(owner: UserId, wallet: WalletId, csv: String, dryRun: Boolean): F[Either[BudgetError, ImportReport]] = {
        val parsed = BudgetCsv.parse(csv)
        (for {
          w     <- ownedWallet(owner, wallet)
          _     <- check(parsed.errors.isEmpty, BudgetError.ImportFailed(parsed.errors))
          known <- lift(txRepo.importKeys(w.id))
          fresh = parsed.rows.distinctBy(_.key(w.id)).filterNot(r => known(r.key(w.id)))
          cs <- lift(catalog.categories(owner))
          wanted =
            fresh.flatMap(r => r.category.map(_ -> (if (r.kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense))).distinct
          missing = wanted.filterNot { case (n, k) => cs.exists(c => c.name.equalsIgnoreCase(n) && c.kind == k) }
          _ <- if (dryRun) EitherT.rightT[F, BudgetError](())
          else lift(missing.traverse_ { case (n, k) =>
            uuid.flatMap(id =>
              catalog.ensureCategory(Category(CategoryId.assume(id), owner, Title.assume(n.take(200)), k, None, None, archived = false))
            )
          })
          has      <- lift(ownedBy(owner, Nil))
          at       <- lift(now)
          rows     <- lift(fresh.traverse(r => uuid.map(id => Drafts.imported(owner, TransactionId.assume(id), w, r, has, at))))
          recorded <- if (dryRun) EitherT.rightT[F, BudgetError](Option.empty[ImportRecord])
          else lift(uuid.flatMap(id => importRepo.record(ImportId.assume(id), owner, w.id, parsed.rows.size, rows, at)))
          inserted = if (dryRun) rows.size else recorded.fold(0)(_.imported)
        } yield ImportReport(parsed.rows.size, inserted, parsed.rows.size - inserted, missing.map(_._1), Nil, recorded.map(_.id))).value
      }

      def exportCsv(user: UserId, from: LocalDate, to: LocalDate): F[String] =
        for {
          ws  <- accessible(user)
          txs <- txRepo.between(ws.map(_.id), from, to)
          cs  <- ws.map(_.ownerId).distinct.flatTraverse(catalog.categories)
          ps  <- ws.map(_.ownerId).distinct.flatTraverse(catalog.payees)
          ts  <- ws.map(_.ownerId).distinct.flatTraverse(catalog.tags)
        } yield BudgetCsv.write(
          txs,
          ws.map(w => w.id -> w).toMap,
          cs.map(c => c.id -> c).toMap,
          ps.map(p => p.id -> p).toMap,
          ts.map(t => t.id -> t).toMap
        )
    }
}
