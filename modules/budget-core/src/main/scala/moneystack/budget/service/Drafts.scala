package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.api.MoneyApi.NewTransaction
import moneystack.budget.domain.*

import cats.syntax.all.*

import java.time.{Instant, LocalDate}

/**
 * Builds transactions from what a user, a CSV file or a schedule gives, checking it against the owner's data. Pure, so
 * that the cats and ZIO apps accept, refuse and fill in exactly the same things.
 */
object Drafts {

  /** What the owner has. `purchases` need only hold the transactions a new refund names. */
  final case class Owned(
      wallets: List[Wallet],
      categories: List[Category],
      payees: List[Payee],
      tags: List[Tag],
      objectives: List[Objective],
      rules: List[Rule],
      purchases: List[Transaction] = Nil
  )

  private def check(ok: Boolean, err: => BudgetError): Either[BudgetError, Unit] = Either.cond(ok, (), err)

  private def kindOf(k: TxKind): CategoryKind = if (k == TxKind.Income) CategoryKind.Income else CategoryKind.Expense

  /** The purchases `b` gives money back for. */
  def refunded(b: NewTransaction): List[TransactionId] = (b.refundOf.toList ++ b.splits.getOrElse(Nil).flatMap(_.refundOf)).distinct

  /** An archived category takes nothing new, but a transaction that has it (`before`) keeps it when edited. */
  def usable(c: Category, before: Set[CategoryId] = Set.empty): Either[BudgetError, Unit] =
    check(!c.archived || before(c.id), BudgetError.Invalid(s"category ${c.name} is archived"))

  /** Checks a request and fills in payee, category, rule effects and default tags. `old` is what an edit replaces. */
  def transaction(
      owner: UserId,
      id: TransactionId,
      b: NewTransaction,
      has: Owned,
      now: Instant,
      old: Option[Transaction]
  ): Either[BudgetError, Transaction] = {
    val splits  = b.splits.getOrElse(Nil)
    val catKind = kindOf(b.kind)
    val before  = old.toList.flatMap(t => t.categoryId.toList ++ t.splits.map(_.categoryId)).toSet

    def category(cid: CategoryId, kind: CategoryKind) =
      for {
        c <- has.categories.find(_.id == cid).toRight(BudgetError.CategoryNotFound(cid))
        _ <- check(b.kind != TxKind.Transfer && c.kind == kind, BudgetError.Invalid(s"category ${c.name} is for ${c.kind.key}"))
        _ <- usable(c, before)
      } yield ()

    for {
      wallet <- has.wallets.find(_.id == b.walletId).toRight(BudgetError.WalletNotFound(b.walletId))
      _      <- check(b.amountMinor > 0, BudgetError.Invalid("amount must be positive"))
      _      <- b.categoryId.traverse_(category(_, catKind))
      // The refund of a purchase takes money off the purchase's kind of category.
      _ <- splits.traverse_(s => category(s.categoryId, if (s.refundOf.isDefined) CategoryKind.Expense else catKind))
      _ <- check(
        splits.isEmpty || (splits.forall(_.amountMinor > 0) && splits.map(_.amountMinor).sum == b.amountMinor && b.categoryId.isEmpty),
        BudgetError.Invalid("splits must be positive, add up to the amount, and replace the category")
      )
      _ <- b.payeeId.traverse_(p => check(has.payees.exists(_.id == p), BudgetError.PayeeNotFound(p)))
      _ <- (b.tags.getOrElse(Nil) ++ splits.flatMap(_.tags)).traverse_(t => check(has.tags.exists(_.id == t), BudgetError.TagNotFound(t)))
      _ <- b.objectiveId.traverse_(o => check(has.objectives.exists(_.id == o), BudgetError.ObjectiveNotFound(o)))
      _ <- destination(b, wallet, has.wallets)
      _ <- check(
        b.refundOf.isEmpty || splits.forall(_.refundOf.isEmpty),
        BudgetError.Invalid("refundOf goes on the transaction or on its splits, not both")
      )
      _ <- refunded(b).traverse_(r =>
        check(b.kind == TxKind.Income, BudgetError.Invalid("a refund is income")) *>
          check(
            has.purchases.exists(t => t.id == r && has.wallets.exists(_.id == t.walletId) && t.kind == TxKind.Expense),
            BudgetError.Invalid("refundOf must be one of your expenses")
          )
      )
    } yield {
      val payee         = b.payeeId.orElse(Option.when(b.kind != TxKind.Transfer)(Payees.find(has.payees, b.title).map(_.id)).flatten)
      val (cat, source) = b.categoryId.map(_ -> CategorySource.Manual)
        .orElse(Option.when(b.kind != TxKind.Transfer && splits.isEmpty)(
          payee.flatMap(p => has.payees.find(_.id == p)).flatMap(defaultCategory(_, catKind, has.categories)).map(_ -> CategorySource.Payee)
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
        splits.map(s => s.copy(tags = s.tags.distinct)),
        b.toWalletId,
        b.toAmountMinor.orElse(Option.when(b.kind == TxKind.Transfer)(b.amountMinor)),
        b.refundOf,
        b.objectiveId,
        old.flatMap(_.scheduleId),
        old.flatMap(_.dueDate),
        b.excludedBudgets.getOrElse(Nil).distinct,
        old.flatMap(_.importKey),
        owner,
        old.fold(now)(_.createdAt),
        // The other side's key stays only while the money still goes to that wallet.
        toImportKey = old.filter(_.toWalletId == b.toWalletId).flatMap(_.toImportKey)
      )
      val ruled = Rules.run(Rules.usable(has.rules, has.categories), draft)._1
      // As with categories, what the author chose beats a rule. Left out, an edit keeps an earlier exclusion.
      val counted = ruled.copy(excludeFromStats = b.excludeFromStats.getOrElse(old.exists(_.excludeFromStats) || ruled.excludeFromStats))
      // An edit says which tags stay, so only a new transaction that names none gets the defaults.
      if (old.isEmpty && b.tags.isEmpty) withDefaultTags(counted, has.categories) else counted
    }
  }

  private def destination(b: NewTransaction, wallet: Wallet, wallets: List[Wallet]): Either[BudgetError, Unit] =
    b.kind match {
      case TxKind.Transfer =>
        for {
          toId <- b.toWalletId.toRight(BudgetError.Invalid("a transfer needs toWalletId"))
          to   <- wallets.find(_.id == toId).toRight(BudgetError.WalletNotFound(toId))
          _    <- check(to.id != wallet.id, BudgetError.Invalid("a transfer needs two different wallets"))
          _    <- check(
            to.currency == wallet.currency || b.toAmountMinor.exists(_ > 0),
            BudgetError.Invalid("a transfer between currencies needs toAmountMinor")
          )
        } yield ()
      case TxKind.Income | TxKind.Expense =>
        check(b.toWalletId.isEmpty && b.toAmountMinor.isEmpty, BudgetError.Invalid("only transfers have a destination wallet"))
    }

  /** The payee's default category, if it fits `kind` and isn't archived. */
  private def defaultCategory(p: Payee, kind: CategoryKind, categories: List[Category]): Option[CategoryId] =
    p.defaultCategoryId.filter(c => categories.exists(x => x.id == c && x.kind == kind && !x.archived))

  /** Adds the default tags of `t`'s category, and to each split without tags those of its own. */
  def withDefaultTags(t: Transaction, categories: List[Category]): Transaction = {
    def of(id: CategoryId) = categories.find(_.id == id).fold(Nil)(_.defaultTags)
    t.copy(
      tags = (t.tags ++ t.categoryId.toList.flatMap(of)).distinct,
      splits = t.splits.map(s => if (s.tags.isEmpty) s.copy(tags = of(s.categoryId)) else s)
    )
  }

  /**
   * A row of a CSV file as a transaction of `wallet`, waiting for review. A category the file names is used even when
   * archived: the file says what the past was.
   */
  def imported(owner: UserId, id: TransactionId, wallet: Wallet, r: CsvRow, has: Owned, now: Instant): Transaction = {
    val kind      = kindOf(r.kind)
    val named     = r.category.flatMap(n => has.categories.find(c => c.name.equalsIgnoreCase(n) && c.kind == kind)).map(_.id)
    val payee     = r.payee.flatMap(n => has.payees.find(p => p.name.equalsIgnoreCase(n))).orElse(Payees.find(has.payees, r.title))
    val fromPayee = payee.flatMap(defaultCategory(_, kind, has.categories))
    val draft     = Transaction(
      id,
      owner,
      wallet.id,
      r.kind,
      r.amountMinor,
      r.date,
      r.title,
      r.note,
      named.orElse(fromPayee),
      if (named.isDefined) CategorySource.Manual else if (fromPayee.isDefined) CategorySource.Payee else CategorySource.Unset,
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
      Some(r.key(wallet.id)),
      owner,
      now,
      needsReview = true
    )
    withDefaultTags(Rules.run(Rules.usable(has.rules, has.categories), draft)._1, has.categories)
  }

  /**
   * The next occurrence of `s` as a transaction, with the date the schedule gives it; `None` when it has ended. `auto`
   * marks a payment nobody confirmed, which waits for review.
   */
  def payment(
      s: Schedule,
      id: TransactionId,
      on: Option[LocalDate],
      amountMinor: Option[Long],
      categories: List[Category],
      auto: Boolean,
      now: Instant
  ): Option[(LocalDate, Transaction)] =
    (Periods.nextDue(s), Periods.scheduled(s, s.nextIndex)).mapN { (due, scheduled) =>
      val t = Transaction(
        id,
        s.ownerId,
        s.walletId,
        s.txKind,
        amountMinor.getOrElse(s.amountMinor),
        on.getOrElse(due),
        s.title,
        s.note,
        s.categoryId,
        if (s.categoryId.isDefined) CategorySource.Schedule else CategorySource.Unset,
        s.payeeId,
        Nil,
        Nil,
        None,
        None,
        None,
        None,
        Some(s.id),
        Some(scheduled),
        Nil,
        None,
        s.ownerId,
        now,
        needsReview = auto
      )
      (scheduled, withDefaultTags(t, categories))
    }
}
