package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.{Catalog, Plans, Transactions, Wallets}
import moneystack.platform.Db

import cats.syntax.all.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.{Schedule as _, *}

import java.time.LocalDate

import Checks.*

/**
 * Looking ahead: budgets with period status, schedules (subscriptions, bills, instalments, repeating items) with
 * upcoming occurrences and payment, and objectives (savings goals, money lent or borrowed). The same rules as the
 * cats app's `PlanService`; the reports themselves are the shared pure functions in `Reports` and `Periods`.
 */
final class PlanService(
    xa: TransactorZIO,
    loader: Loader,
    wallets: Wallets,
    catalog: Catalog,
    plans: Plans
) {

  import PlanService.*

  // ---- budgets ----

  def createBudget(owner: UserId, b: NewBudget): IO[BudgetError, Budget] =
    for {
      ws <- wallets.owned(owner)
      cs <- catalog.categories(owner)
      len = b.periodLength.getOrElse(1)
      _ <- check(b.amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      _ <- check(len >= 1 && len <= 366, BudgetError.Invalid("the period length must be 1-366"))
      _ <- check(b.recurrence != Recurrence.Custom || b.endDate.isDefined, BudgetError.Invalid("a custom budget needs an end date"))
      _ <- check(b.endDate.forall(!_.isBefore(b.startDate)), BudgetError.Invalid("the end date is before the start"))
      _ <- ZIO.foreachDiscard(b.walletIds.getOrElse(Nil))(w => check(ws.exists(_.id == w), BudgetError.WalletNotFound(w)))
      cats = b.categoryIds.getOrElse(Nil) ++ b.excludedCategoryIds.getOrElse(Nil) ++ b.categoryLimits.getOrElse(Nil).map(_.categoryId)
      _   <- ZIO.foreachDiscard(cats)(c => check(cs.exists(_.id == c), BudgetError.CategoryNotFound(c)))
      _   <- check(b.categoryLimits.getOrElse(Nil).forall(_.amountMinor > 0), BudgetError.Invalid("category limits must be positive"))
      id  <- uuid
      now <- Clock.instant
      out <- plans.createBudget(
        Budget(
          BudgetId.assume(id),
          owner,
          b.name,
          b.amountMinor,
          b.currency,
          b.recurrence,
          len,
          b.startDate,
          b.endDate,
          b.walletIds.getOrElse(Nil).distinct,
          b.categoryIds.getOrElse(Nil).distinct,
          b.excludedCategoryIds.getOrElse(Nil).distinct,
          b.income.getOrElse(false),
          b.rollover.getOrElse(false),
          b.categoryLimits.getOrElse(Nil).distinctBy(_.categoryId),
          b.pinned.getOrElse(false),
          archived = false,
          now
        )
      )
    } yield out

  def deleteBudget(owner: UserId, id: BudgetId): IO[BudgetError, Unit] =
    plans.deleteBudget(owner, id).flatMap(deleted => check(deleted, BudgetError.BudgetNotFound(id)))

  /** Every unarchived budget with its current period; budgets not running on `asOf` have no status. */
  def budgets(owner: UserId, asOf: LocalDate): IO[BudgetError, List[BudgetView]] =
    (plans.budgets(owner).map(_.filterNot(_.archived)) <&> plans.periodMarks(owner) <&> plans.schedules(owner)).flatMap {
      (bs, marks, schedules) =>
        // A budget reads its current period and the ones before it: one for rollover, up to 3 for the usual pace.
        val periods = bs.flatMap(b =>
          Periods.periodOf(b, asOf).toList.flatMap(p =>
            Iterator.iterate(Option(p))(_.flatMap(Periods.previous(b, _))).takeWhile(_.isDefined).flatten.take(1 + Reports.PaceHistory)
          )
        )
        val span    = Option.when(periods.nonEmpty)(Period(periods.map(_.from).min, periods.map(_.to).max))
        val byStart = marks.groupBy(_.budgetId).view.mapValues(_.map(m => m.periodStart -> m).toMap).toMap
        span.fold(loader.reference(owner))(loader.within(owner, _)).flatMap { snap =>
          val paid = snap.transactions.flatMap(t => (t.scheduleId, t.dueDate).tupled).toSet
          ZIO.fromEither(bs.map(_.currency).distinct.traverse(c => snap.entries(c).map(c -> _)).map(_.toMap).flatMap { byCurrency =>
            bs.traverse { b =>
              Periods.periodOf(b, asOf).fold(Right(Nil))(p =>
                Reports.planned(b, schedules, paid, p, snap.categories, snap.walletsById, snap.fx)
              ).map { planned =>
                val marks = byStart.getOrElse(b.id, Map.empty)
                BudgetView(b, Reports.status(b, byCurrency(b.currency), snap.categories, asOf, marks, planned))
              }
            }
          })
        }
    }

  private def budget(owner: UserId, id: BudgetId): IO[BudgetError, Budget] =
    plans.budgets(owner).flatMap(bs => found(bs.find(_.id == id), BudgetError.BudgetNotFound(id)))

  /** The budget, if `owner` has it and `start` begins one of its periods. */
  private def periodOf(owner: UserId, id: BudgetId, start: LocalDate): IO[BudgetError, Budget] =
    budget(owner, id).tap(b =>
      check(Periods.periodOf(b, start).exists(_.from == start), BudgetError.Invalid(s"$start doesn't start a period of this budget"))
    )

  /** `start` must be the first day of one of the budget's periods. `None` clears the note. */
  def setPeriodNote(owner: UserId, id: BudgetId, start: LocalDate, note: Option[String]): IO[BudgetError, BudgetPeriodMark] = {
    val text = note.map(_.trim).filter(_.nonEmpty)
    periodOf(owner, id, start) *>
      check(text.forall(_.length <= 2000), BudgetError.Invalid("a note is at most 2000 characters")) *>
      plans.setPeriodNote(id, start, text)
  }

  /** With `reset`, that period starts without the previous one's rollover. */
  def setRolloverReset(owner: UserId, id: BudgetId, start: LocalDate, reset: Boolean): IO[BudgetError, BudgetPeriodMark] =
    periodOf(owner, id, start) *> plans.setRolloverReset(id, start, reset)

  def budgetHistory(owner: UserId, id: BudgetId, asOf: LocalDate, periods: Int): IO[BudgetError, List[PeriodSpend]] =
    for {
      b    <- budget(owner, id)
      snap <- loader.load(owner)
      es   <- ZIO.fromEither(snap.entries(b.currency))
    } yield Reports.history(b, es, snap.categories, asOf, periods.max(1).min(60)).map((p, s) => PeriodSpend(p, s, b.amountMinor))

  /** The budget's periods from `n` before the one containing `asOf` through that one, as one span. */
  private def span(b: Budget, asOf: LocalDate, n: Int): Option[Period] = {
    val ps = Periods.periodOf(b, asOf).toList
      .flatMap(p => Iterator.iterate(Option(p))(_.flatMap(Periods.previous(b, _))).takeWhile(_.isDefined).flatten.take(n + 1))
    Option.when(ps.nonEmpty)(Period(ps.map(_.from).min, ps.map(_.to).max))
  }

  /** Last and mean spending over up to `periods` (1-12) periods before the one containing `asOf`. */
  def budgetAverages(owner: UserId, id: BudgetId, asOf: LocalDate, periods: Int): IO[BudgetError, BudgetAverages] = {
    val n = periods.max(1).min(MaxAveragePeriods)
    for {
      b    <- budget(owner, id)
      snap <- span(b, asOf, n).fold(loader.reference(owner))(loader.within(owner, _))
      es   <- ZIO.fromEither(snap.entries(b.currency))
    } yield Reports.averages(b, es, snap.categories, asOf, n)
  }

  /** Every transaction the budget counts in its period containing `asOf`, newest first. */
  def budgetTransactions(owner: UserId, id: BudgetId, asOf: LocalDate): IO[BudgetError, PeriodTransactions] =
    for {
      b    <- budget(owner, id)
      p    <- found(Periods.periodOf(b, asOf), BudgetError.Invalid(s"the budget isn't running on $asOf"))
      snap <- loader.within(owner, p)
      es   <- ZIO.fromEither(snap.entries(b.currency))
      ids = Reports.counted(b, es, p, snap.categories).map(_.txId).toSet
    } yield PeriodTransactions(p, snap.transactions.filter(t => ids(t.id)).sortBy(t => (t.date, t.createdAt)).reverse)

  /** Spending in `period` that none of `owner`'s budgets counts, by category, in `currency`. */
  def unbudgeted(owner: UserId, period: Period, currency: CurrencyCode): IO[BudgetError, List[CategoryTotal]] =
    (plans.budgets(owner) <&> loader.within(owner, period)).flatMap((bs, snap) =>
      ZIO.fromEither(snap.entries(currency).map(Reports.unbudgeted(bs, _, period, snap.categories)))
    )

  /** The transactions behind [[unbudgeted]], newest first. */
  def unbudgetedTransactions(owner: UserId, period: Period, currency: CurrencyCode): IO[BudgetError, PeriodTransactions] =
    (plans.budgets(owner) <&> loader.within(owner, period)).flatMap((bs, snap) =>
      ZIO.fromEither(snap.entries(currency)).map { es =>
        val ids = Reports.unbudgetedEntries(bs, es, period, snap.categories).map(_.txId).toSet
        PeriodTransactions(period, snap.transactions.filter(t => ids(t.id)).sortBy(t => (t.date, t.createdAt)).reverse)
      }
    )

  /** `owner`'s unarchived wallets day by day: what happened, what is planned, and the balance that leaves. */
  def calendar(owner: UserId, p: Period, today: LocalDate, currency: CurrencyCode): IO[BudgetError, BudgetCalendar] =
    for {
      _     <- check(p.days <= Calendars.MaxDays, BudgetError.Invalid(s"a calendar has at most ${Calendars.MaxDays} days"))
      ws    <- wallets.owned(owner).map(_.filterNot(_.archived))
      ss    <- plans.schedules(owner)
      snap  <- loader.within(owner, p)
      moves <- loader.movedByDay(ws, p.to)
      out   <- ZIO.fromEither(
        snap.entries(currency, Some(ws.map(_.id))).flatMap(Calendars.build(ws, moves, ss, _, p, today, snap.fx, currency))
      )
    } yield out

  // ---- schedules ----

  def createSchedule(owner: UserId, b: NewSchedule): IO[BudgetError, Schedule] =
    for {
      ws <- wallets.owned(owner)
      cs <- catalog.categories(owner)
      ps <- catalog.payees(owner)
      _  <- check(ws.exists(_.id == b.walletId), BudgetError.WalletNotFound(b.walletId))
      _  <- check(b.txKind != TxKind.Transfer, BudgetError.Invalid("schedules record income or expenses"))
      _  <- check(b.amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      _  <- check(b.interval.forall(i => i >= 1 && i <= 366), BudgetError.Invalid("the interval must be 1-366"))
      _  <- check(b.maxOccurrences.forall(_ > 0), BudgetError.Invalid("max occurrences must be positive"))
      _  <- check(b.endDate.forall(!_.isBefore(b.startDate)), BudgetError.Invalid("the end date is before the start"))
      _  <- check(b.remindDaysBefore.forall(d => d >= 0 && d <= 60), BudgetError.Invalid("reminders are 0-60 days ahead"))
      _  <- ZIO.foreachDiscard(b.categoryId)(c =>
        check(cs.exists(x => x.id == c && (x.kind == CategoryKind.Income) == (b.txKind == TxKind.Income)), BudgetError.CategoryNotFound(c))
      )
      _ <- ZIO.foreachDiscard(b.categoryId.flatMap(c => cs.find(_.id == c)))(c => ZIO.fromEither(Drafts.usable(c)))
      _ <- check(
        !b.lastDayOfMonth.contains(true) || b.frequency == Frequency.Monthly || b.frequency == Frequency.Yearly,
        BudgetError.Invalid("the last day of the month is for monthly and yearly schedules")
      )
      _   <- ZIO.foreachDiscard(b.payeeId)(p => check(ps.exists(_.id == p), BudgetError.PayeeNotFound(p)))
      id  <- uuid
      now <- Clock.instant
      out <- plans.createSchedule(
        Schedule(
          ScheduleId.assume(id),
          owner,
          b.kind,
          b.title,
          b.walletId,
          b.txKind,
          b.amountMinor,
          b.categoryId,
          b.payeeId,
          b.note,
          b.frequency,
          b.interval.getOrElse(1),
          b.startDate,
          b.endDate,
          b.maxOccurrences,
          b.autoPay.getOrElse(false),
          b.remindDaysBefore.getOrElse(3),
          0,
          active = true,
          now,
          b.lastDayOfMonth.getOrElse(false)
        )
      )
    } yield out

  def setScheduleActive(owner: UserId, id: ScheduleId, active: Boolean): UIO[Option[Schedule]] = plans.setScheduleActive(owner, id, active)

  /** Moves the next payment only, to a day between the ones around it; `None` puts it back on its own day. */
  def moveNext(owner: UserId, id: ScheduleId, to: Option[LocalDate]): IO[BudgetError, Schedule] =
    for {
      s <- owned(owner, id)
      _ <- found(Periods.nextDue(s), BudgetError.ScheduleFinished(id))
      _ <- check(to.forall(Periods.canMoveTo(s, _)), BudgetError.Invalid("the date must be between the previous payment and the one after"))
      moved <- plans.moveNext(owner, id, s.nextIndex, to).someOrFail(BudgetError.Invalid("the schedule changed meanwhile; retry"))
    } yield moved

  def schedules(owner: UserId): UIO[List[ScheduleView]] =
    plans.schedules(owner).map(_.map(s => ScheduleView(s, Periods.nextDue(s), Periods.monthlyCost(s).toLong)))

  /** Unpaid occurrences up to `days` ahead, plus anything overdue. */
  def upcoming(owner: UserId, today: LocalDate, days: Int): UIO[List[Upcoming]] = (plans.schedules(owner) <&> wallets.owned(owner)).map {
    (ss, ws) =>
      val ccy = ws.map(w => w.id -> w.currency).toMap
      ss.flatMap { s =>
        Periods.occurrences(s, LocalDate.MIN, today.plusDays(days.toLong.max(0))).take(366).map { (_, due) =>
          Upcoming(
            s.id,
            s.title,
            s.kind,
            s.txKind,
            due,
            s.amountMinor,
            ccy.getOrElse(s.walletId, CurrencyCode.USD),
            due.isBefore(today),
            !due.isAfter(today.plusDays(s.remindDaysBefore.toLong))
          )
        }
      }.sortBy(_.due)
  }

  private def owned(owner: UserId, id: ScheduleId): IO[BudgetError, Schedule] =
    plans.schedules(owner).flatMap(ss => found(ss.find(_.id == id), BudgetError.ScheduleNotFound(id)))

  /**
   * Records occurrence `s.nextIndex` and moves the schedule on, in one transaction. `auto` marks a payment nobody
   * confirmed, which waits for review.
   */
  private def record(
      s: Schedule,
      on: Option[LocalDate],
      amount: Option[Long],
      categories: List[Category],
      auto: Boolean
  ): IO[BudgetError, Transaction] =
    for {
      id       <- uuid
      now      <- Clock.instant
      (day, t) <- found(Drafts.payment(s, TransactionId.assume(id), on, amount, categories, auto, now), BudgetError.ScheduleFinished(s.id))
      saved    <- Db.transactE(xa) {
        val already = BudgetError.AlreadyRecorded(s.id, day)
        Transactions.insertIfNew(t) match {
          case None        => Left(already)
          case Some(saved) => Either.cond(Plans.advance(s.id, s.nextIndex, s.nextIndex + 1), saved, already)
        }
      }
    } yield saved

  /** Records the next occurrence as a transaction (optionally on another date or for another amount). */
  def pay(owner: UserId, id: ScheduleId, on: Option[LocalDate], amountMinor: Option[Long]): IO[BudgetError, Transaction] =
    for {
      s  <- owned(owner, id)
      _  <- check(amountMinor.forall(_ > 0), BudgetError.Invalid("the amount must be positive"))
      cs <- catalog.categories(owner)
      t  <- record(s, on, amountMinor, cs, auto = false)
    } yield t

  def skip(owner: UserId, id: ScheduleId): IO[BudgetError, Option[LocalDate]] =
    for {
      s     <- owned(owner, id)
      _     <- found(Periods.nextDue(s), BudgetError.ScheduleFinished(id))
      moved <- Db.transact(xa)(Plans.advance(s.id, s.nextIndex, s.nextIndex + 1))
      _     <- check(moved, BudgetError.Invalid("the schedule changed meanwhile; retry"))
    } yield Periods.nextDue(s.advanced)

  /** Records every auto-pay occurrence due on or before `asOf`; safe to run repeatedly. */
  def processDue(owner: UserId, asOf: LocalDate): UIO[Int] = (plans.schedules(owner) <&> catalog.categories(owner)).flatMap { (ss, cs) =>
    ZIO.foreach(ss.filter(s => s.active && s.autoPay)) { s =>
      // Pay one occurrence at a time from the latest state until nothing is due.
      def loop(cur: Schedule, n: Int): UIO[Int] =
        Periods.nextDue(cur).filter(!_.isAfter(asOf)) match {
          case None    => ZIO.succeed(n)
          case Some(_) =>
            record(cur, None, None, cs, auto = true).foldZIO(_ => ZIO.succeed(n), _ => loop(cur.advanced, n + 1))
        }
      loop(s, 0)
    }.map(_.sum)
  }

  def subscriptionCost(owner: UserId, currency: CurrencyCode, asOf: LocalDate): IO[BudgetError, SubscriptionCost] =
    (plans.schedules(owner) <&> loader.reference(owner)).flatMap { (ss, snap) =>
      val subs =
        ss.filter(s => s.active && s.kind == ScheduleKind.Subscription && s.txKind == TxKind.Expense && Periods.nextDue(s).isDefined)
      ZIO.fromEither(subs.traverse { s =>
        val ccy = snap.walletsById.get(s.walletId).fold(currency)(_.currency)
        Reports.convert(snap.fx, Periods.monthlyCost(s).toLong, ccy, currency, asOf)
      }.map(ms => SubscriptionCost(currency, ms.sum, ms.sum * 12, subs.size)))
    }

  // ---- objectives ----

  def createObjective(owner: UserId, b: NewObjective): IO[BudgetError, Objective] =
    for {
      _   <- check(b.targetMinor > 0, BudgetError.Invalid("the target must be positive"))
      id  <- uuid
      now <- Clock.instant
      o   <- plans.createObjective(
        Objective(
          ObjectiveId.assume(id),
          owner,
          b.kind,
          b.name,
          b.targetMinor,
          b.currency,
          b.dueDate,
          b.counterparty,
          archived = false,
          now
        )
      )
    } yield o

  def setObjectiveArchived(owner: UserId, id: ObjectiveId, archived: Boolean): UIO[Option[Objective]] =
    plans.setObjectiveArchived(owner, id, archived)

  def objectives(owner: UserId): IO[BudgetError, List[ObjectiveProgress]] = (plans.objectives(owner) <&> loader.load(owner)).flatMap {
    (os, snap) =>
      ZIO.fromEither(os.traverse { o =>
        snap.transactions.filter(_.objectiveId.contains(o.id)).traverse { t =>
          val ccy = snap.walletsById.get(t.walletId).fold(o.currency)(_.currency)
          Reports.convert(snap.fx, t.amountMinor, ccy, o.currency, t.date).map(t.kind -> _)
        }.map(Reports.objective(o, _))
      })
  }
}

object PlanService {

  export moneystack.budget.api.PlanApi.*

  val layer: URLayer[TransactorZIO & Loader & Wallets & Catalog & Plans, PlanService] = ZLayer.derive[PlanService]
}
