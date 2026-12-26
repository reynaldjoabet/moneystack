package moneystack.budget.domain

import moneystack.domain.*
import moneystack.platform.FxTable

import cats.syntax.all.*

import java.time.{DayOfWeek, LocalDate, YearMonth}
import java.time.temporal.{ChronoUnit, TemporalAdjusters}
import scala.math.BigDecimal.RoundingMode

/**
 * Income or spending attributed to one category, in a reporting currency.
 * Splits become one entry each; a refund is negative spending in the
 * refunded category; transfers are not income or spending.
 */
final case class Entry(
    txId: TransactionId,
    date: LocalDate,
    walletId: WalletId,
    kind: CategoryKind,
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    amountMinor: Long,
    excludedBudgets: List[BudgetId],
    tags: List[TagId] = Nil
)

final case class Summary(
    from: LocalDate,
    to: LocalDate,
    currency: CurrencyCode,
    incomeMinor: Long,
    expenseMinor: Long,
    netMinor: Long,
    savingsRatePct: Option[BigDecimal],
    averageDailyExpenseMinor: Long,
    transactions: Int
)

final case class CategoryTotal(
    categoryId: Option[CategoryId],
    name: String,
    amountMinor: Long,
    pct: BigDecimal,
    subcategories: List[CategoryTotal]
)

enum Bucket(val key: String) {
  case Day   extends Bucket("day")
  case Week  extends Bucket("week")
  case Month extends Bucket("month")
}
object Bucket extends Keyed[Bucket] { def key(a: Bucket) = a.key }

final case class TrendPoint(start: LocalDate, incomeMinor: Long, expenseMinor: Long, netMinor: Long)

final case class CategoryChange(
    categoryId: Option[CategoryId],
    name: String,
    currentMinor: Long,
    previousMinor: Long,
    changeMinor: Long,
    changePct: Option[BigDecimal]
)

final case class FlowLink(source: String, target: String, valueMinor: Long)

final case class WalletBalance(
    walletId: WalletId,
    name: Title,
    kind: WalletKind,
    currency: CurrencyCode,
    balanceMinor: Long,
    baseMinor: Long
)

final case class Streak(current: Int, longest: Int, loggedToday: Boolean)

final case class Recap(
    month: YearMonth,
    summary: Summary,
    topCategories: List[CategoryTotal],
    largestExpense: Option[TransactionId],
    previousExpenseMinor: Long,
    expenseChangePct: Option[BigDecimal]
)

final case class LimitStatus(categoryId: CategoryId, name: String, limitMinor: Option[Long], spentMinor: Long)

/**
 * `availableMinor` is the amount plus any rollover; the daily allowance spreads
 * what's left over the remaining days; `projectedMinor` extrapolates the pace so far.
 */
final case class BudgetStatus(
    budgetId: BudgetId,
    name: Title,
    period: Period,
    currency: CurrencyCode,
    amountMinor: Long,
    rolloverMinor: Long,
    availableMinor: Long,
    spentMinor: Long,
    remainingMinor: Long,
    usedPct: BigDecimal,
    daysLeft: Long,
    dailyAllowanceMinor: Long,
    projectedMinor: Long,
    over: Boolean,
    categories: List[LimitStatus],
    note: Option[String] = None,
    rolloverReset: Boolean = false,
    pace: Option[Pace] = None,
    bills: List[ScheduledBill] = Nil,
    uncoveredMinor: Long = 0L
)

/**
 * A scheduled payment due in a budget's period, in the budget's currency. Unpaid bills are `covered`, in due order,
 * while what is left of the budget still pays for them; `uncoveredMinor` on the status is how much is missing.
 */
final case class ScheduledBill(scheduleId: ScheduleId, title: Title, due: LocalDate, amountMinor: Long, paid: Boolean, covered: Boolean)

/** What a budget's earlier periods spent: the last one, and the mean over `periods` of them. */
final case class BudgetAverages(
    budgetId: BudgetId,
    amountMinor: Long,
    periods: Int,
    lastSpentMinor: Option[Long],
    averageSpentMinor: Option[Long]
)

/**
 * Where spending would usually be by today in the current period, as a share of the available amount. The first of
 * these that applies sets it (`source`):
 *   - history: the median share that up to 3 past periods with spending had spent by the same point (needs 2);
 *   - schedule: the budget's scheduled payments due by today, plus the share of days elapsed of whatever the
 *     scheduled payments leave of the available amount;
 *   - even: the share of days elapsed.
 * `aheadMinor` is how far spending runs ahead of `expectedMinor`.
 */
final case class Pace(source: String, expectedPct: BigDecimal, expectedMinor: Long, aheadMinor: Long, ahead: Boolean)

/**
 * Spending under one tag; a transaction with several of the asked tags counts under each. `overTarget` compares
 * `pctOfIncome` with the tag's target, when there is both.
 */
final case class TagTotal(
    tagId: TagId,
    name: String,
    amountMinor: Long,
    pctOfTags: BigDecimal,
    pctOfIncome: Option[BigDecimal],
    targetPct: Option[BigDecimal] = None,
    overTarget: Option[Boolean] = None
)

/** For goals `amountMinor` is saved; for loans it is outstanding. */
final case class ObjectiveProgress(
    objective: Objective,
    principalMinor: Long,
    repaidMinor: Long,
    amountMinor: Long,
    remainingMinor: Long,
    pct: BigDecimal,
    linked: Int
)

object Reports {

  private def pct(part: BigDecimal, whole: BigDecimal): BigDecimal =
    if (whole == 0) BigDecimal(0) else (part / whole * 100).setScale(2, RoundingMode.HALF_EVEN)

  private def minor(x: BigDecimal): Long = x.setScale(0, RoundingMode.HALF_EVEN).toLong

  /** Converts minor units between currencies on a date. */
  def convert(fx: FxTable, amountMinor: Long, from: CurrencyCode, to: CurrencyCode, date: LocalDate): Either[BudgetError, Long] =
    fx.convertOpt(BigDecimal(amountMinor), from, to, date).map(minor).toRight(BudgetError.MissingFxRate(from, to))

  def entries(
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[Entry]] = {
    val byId = txs.map(t => t.id -> t).toMap
    // A refund of an excluded purchase is left out too, so the category's spending can't go negative.
    def ofExcluded(purchase: Option[TransactionId]) = purchase.flatMap(byId.get).exists(_.excludeFromStats)
    def excluded(t: Transaction)                    = t.excludeFromStats || ofExcluded(t.refundOf)
    txs.filter(t => t.kind != TxKind.Transfer && !excluded(t)).foldLeft[Either[BudgetError, List[Entry]]](Right(Nil)) { (acc, t) =>
      val ccy           = wallets.get(t.walletId).map(_.currency).getOrElse(currency)
      def conv(x: Long) = convert(fx, x, ccy, currency, t.date)
      acc.flatMap { list =>
        (t.kind, t.refundOf) match {
          case (TxKind.Income, Some(orig)) =>
            conv(-t.amountMinor).map(a =>
              Entry(
                t.id,
                t.date,
                t.walletId,
                CategoryKind.Expense,
                t.categoryId.orElse(byId.get(orig).flatMap(_.categoryId)),
                t.payeeId,
                a,
                t.excludedBudgets,
                t.tags
              ) :: list
            )
          case (kind, _) =>
            val ck =
              if (kind == TxKind.Income) CategoryKind.Income else CategoryKind.Expense
            def entry(k: CategoryKind, cat: Option[CategoryId], amt: Long, tags: List[TagId]) =
              conv(amt).map(a => Entry(t.id, t.date, t.walletId, k, cat, t.payeeId, a, t.excludedBudgets, tags))
            val parts =
              if (t.splits.isEmpty) List(entry(ck, t.categoryId, t.amountMinor, t.tags))
              else
                t.splits.filterNot(s => ofExcluded(s.refundOf)).map { s =>
                  val tags = (t.tags ++ s.tags).distinct
                  if (s.refundOf.isDefined) entry(CategoryKind.Expense, Some(s.categoryId), -s.amountMinor, tags)
                  else entry(ck, Some(s.categoryId), s.amountMinor, tags)
                }
            parts.sequence.map(_.reverse ++ list)
        }
      }
    }.map(_.reverse)
  }

  /**
   * Tagged transfers as spending from the wallet they leave, for a tag analysis that counts money moved to savings.
   * Only transfers out of one of `wallets` count, so a transfer between two of them counts once.
   */
  def transferEntries(
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[Entry]] =
    txs.filter(t => t.kind == TxKind.Transfer && t.tags.nonEmpty && !t.excludeFromStats).flatMap(t => wallets.get(t.walletId).map(t -> _))
      .traverse { case (t, w) =>
        convert(fx, t.amountMinor, w.currency, currency, t.date)
          .map(a => Entry(t.id, t.date, t.walletId, CategoryKind.Expense, None, t.payeeId, a, t.excludedBudgets, t.tags))
      }

  private def within(es: List[Entry], p: Period) = es.filter(e => p.contains(e.date))

  def summary(es: List[Entry], p: Period, currency: CurrencyCode): Summary = {
    val in      = within(es, p)
    val income  = in.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
    val expense = in.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum
    Summary(
      p.from,
      p.to,
      currency,
      income,
      expense,
      income - expense,
      Option.when(income > 0)(pct(BigDecimal(income - expense), BigDecimal(income))),
      minor(BigDecimal(expense) / p.days),
      in.map(_.txId).distinct.size
    )
  }

  /** Totals per top-level category (subcategories roll up and are listed beneath). */
  def byCategory(es: List[Entry], p: Period, kind: CategoryKind, categories: List[Category]): List[CategoryTotal] = {
    val cats                         = categories.map(c => c.id -> c).toMap
    val in                           = within(es, p).filter(_.kind == kind)
    val total                        = BigDecimal(in.map(_.amountMinor).sum)
    def name(id: Option[CategoryId]) = id.flatMap(cats.get).fold("Uncategorized")(_.name)
    def top(id: Option[CategoryId])  = id.flatMap(cats.get).fold(id)(c => c.parentId.orElse(Some(c.id)))
    in.groupBy(e => top(e.categoryId)).toList.map { case (parent, rows) =>
      val subs = rows.filter(r => r.categoryId != parent).groupBy(_.categoryId).toList.map { case (sub, rs) =>
        val a = rs.map(_.amountMinor).sum
        CategoryTotal(sub, name(sub), a, pct(BigDecimal(a), total), Nil)
      }.sortBy(-_.amountMinor)
      val a = rows.map(_.amountMinor).sum
      CategoryTotal(parent, name(parent), a, pct(BigDecimal(a), total), subs)
    }.sortBy(-_.amountMinor)
  }

  def bucketStart(d: LocalDate, b: Bucket): LocalDate = b match {
    case Bucket.Day   => d
    case Bucket.Week  => d.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.MONDAY))
    case Bucket.Month => d.withDayOfMonth(1)
  }

  /** Income and spending per bucket, including empty buckets. */
  def trend(es: List[Entry], p: Period, b: Bucket): List[TrendPoint] = {
    val step = b match { case Bucket.Day => ChronoUnit.DAYS; case Bucket.Week => ChronoUnit.WEEKS; case Bucket.Month => ChronoUnit.MONTHS }
    val starts  = Iterator.iterate(bucketStart(p.from, b))(_.plus(1, step)).takeWhile(!_.isAfter(p.to)).toList
    val grouped = within(es, p).groupBy(e => bucketStart(e.date, b))
    starts.map { s =>
      val rows = grouped.getOrElse(s, Nil)
      val i    = rows.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
      val x    = rows.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum
      TrendPoint(s, i, x, i - x)
    }
  }

  /** The same-length period immediately before `p`. */
  def previousPeriod(p: Period): Period = Period(p.from.minusDays(p.days), p.from.minusDays(1))

  /** Spending per top-level category against the previous period, biggest increase first. */
  def compare(es: List[Entry], p: Period, categories: List[Category]): List[CategoryChange] = {
    val now    = byCategory(es, p, CategoryKind.Expense, categories).map(c => c.categoryId -> c).toMap
    val before = byCategory(es, previousPeriod(p), CategoryKind.Expense, categories).map(c => c.categoryId -> c).toMap
    (now.keySet ++ before.keySet).toList.map { id =>
      val cur  = now.get(id).fold(0L)(_.amountMinor)
      val prev = before.get(id).fold(0L)(_.amountMinor)
      CategoryChange(
        id,
        now.get(id).orElse(before.get(id)).fold("Uncategorized")(_.name),
        cur,
        prev,
        cur - prev,
        Option.when(prev != 0)(pct(BigDecimal(cur - prev), BigDecimal(prev)))
      )
    }.sortBy(c => -c.changeMinor)
  }

  /** Money flow for a Sankey chart: income categories into "Income", out to spending categories and savings. */
  def cashflow(es: List[Entry], p: Period, categories: List[Category]): List[FlowLink] = {
    val income  = byCategory(es, p, CategoryKind.Income, categories)
    val expense = byCategory(es, p, CategoryKind.Expense, categories)
    val in      = income.map(_.amountMinor).sum
    val out     = expense.map(_.amountMinor).sum
    income.filter(_.amountMinor > 0).map(c => FlowLink(c.name, "Income", c.amountMinor)) ++
      Option.when(out > in)(FlowLink("Deficit", "Income", out - in)).toList ++
      expense.filter(_.amountMinor > 0).map(c => FlowLink("Income", c.name, c.amountMinor)) ++
      Option.when(in > out)(FlowLink("Income", "Savings", in - out)).toList
  }

  /** Signed effect of a transaction on each wallet it touches, in the wallet's own currency. */
  def effects(t: Transaction): List[(WalletId, Long)] = t.kind match {
    case TxKind.Income   => List(t.walletId -> t.amountMinor)
    case TxKind.Expense  => List(t.walletId -> -t.amountMinor)
    case TxKind.Transfer => (t.walletId -> -t.amountMinor) :: t.toWalletId.map(_ -> t.toAmountMinor.getOrElse(t.amountMinor)).toList
  }

  def balances(
      wallets: List[Wallet],
      txs: List[Transaction],
      asOf: LocalDate,
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[WalletBalance]] =
    balances(wallets, txs.filter(!_.date.isAfter(asOf)).flatMap(effects).groupMapReduce(_._1)(_._2)(_ + _), asOf, fx, currency)

  /** Balances from what has already `moved` in or out of each wallet. */
  def balances(
      wallets: List[Wallet],
      moved: Map[WalletId, Long],
      asOf: LocalDate,
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[WalletBalance]] =
    wallets.foldLeft[Either[BudgetError, List[WalletBalance]]](Right(Nil)) { (acc, w) =>
      val native = w.openingBalanceMinor + moved.getOrElse(w.id, 0L)
      acc.flatMap(l =>
        convert(fx, native, w.currency, currency, asOf).map(b => WalletBalance(w.id, w.name, w.kind, w.currency, native, b) :: l)
      )
    }.map(_.reverse)

  /** Consecutive days with at least one transaction, counting back from today (or yesterday if nothing yet today). */
  def streak(dates: Set[LocalDate], today: LocalDate): Streak = {
    val start   = if (dates(today)) today else today.minusDays(1)
    val current = Iterator.iterate(start)(_.minusDays(1)).takeWhile(dates).size
    val longest = dates.toList.sorted.foldLeft((0, 0, Option.empty[LocalDate])) { case ((best, run, prev), d) =>
      val r = if (prev.contains(d.minusDays(1))) run + 1 else 1
      (best.max(r), r, Some(d))
    }._1
    Streak(current, longest, dates(today))
  }

  def recap(es: List[Entry], month: YearMonth, categories: List[Category], currency: CurrencyCode): Recap = {
    val p           = Period(month.atDay(1), month.atEndOfMonth)
    val prev        = Period(month.minusMonths(1).atDay(1), month.minusMonths(1).atEndOfMonth)
    val s           = summary(es, p, currency)
    val prevExpense = summary(es, prev, currency).expenseMinor
    val largest     =
      within(es, p).filter(_.kind == CategoryKind.Expense).groupMapReduce(_.txId)(_.amountMinor)(_ + _).maxByOption(_._2).map(_._1)
    Recap(
      month,
      s,
      byCategory(es, p, CategoryKind.Expense, categories).take(3),
      largest,
      prevExpense,
      Option.when(prevExpense != 0)(pct(BigDecimal(s.expenseMinor - prevExpense), BigDecimal(prevExpense)))
    )
  }

  // ---- budgets ----

  /** A category filter covers its subcategories too. */
  private def expand(ids: List[CategoryId], categories: List[Category]): Set[CategoryId] =
    ids.toSet ++ categories.filter(c => c.parentId.exists(ids.contains)).map(_.id)

  /** Whether `b` counts `e` on whatever day it falls; `included`/`excluded` are its expanded category filters. */
  private def covers(b: Budget, e: Entry, included: Set[CategoryId], excluded: Set[CategoryId]): Boolean =
    e.kind == (if (b.income) CategoryKind.Income else CategoryKind.Expense) &&
      !e.excludedBudgets.contains(b.id) &&
      (b.walletIds.isEmpty || b.walletIds.contains(e.walletId)) &&
      (b.categoryIds.isEmpty || e.categoryId.exists(included.contains)) &&
      !e.categoryId.exists(excluded.contains)

  /** Entries a budget counts in `p` (already in the budget's currency). */
  def counted(b: Budget, es: List[Entry], p: Period, categories: List[Category]): List[Entry] = {
    val included = expand(b.categoryIds, categories)
    val excluded = expand(b.excludedCategoryIds, categories)
    within(es, p).filter(covers(b, _, included, excluded))
  }

  /**
   * Spending in `p` that none of `budgets` counts, by category: what has no budget yet. A budget covers only the days
   * it runs; income budgets and archived ones cover nothing.
   */
  def unbudgeted(budgets: List[Budget], es: List[Entry], p: Period, categories: List[Category]): List[CategoryTotal] =
    byCategory(unbudgetedEntries(budgets, es, p, categories), p, CategoryKind.Expense, categories)

  /** The entries behind [[unbudgeted]]. */
  def unbudgetedEntries(budgets: List[Budget], es: List[Entry], p: Period, categories: List[Category]): List[Entry] = {
    val spending = budgets.filter(b => !b.income && !b.archived)
      .map(b => (b, expand(b.categoryIds, categories), expand(b.excludedCategoryIds, categories)))
    within(es, p).filter(e =>
      e.kind == CategoryKind.Expense &&
        !spending.exists { case (b, in, out) => Periods.periodOf(b, e.date).isDefined && covers(b, e, in, out) }
    )
  }

  /**
   * The budget's period containing `asOf`. `marks` are what the user set on its periods, by first day: a reset
   * period starts without the previous one's rollover. `es` must cover up to 3 periods before for the pace, and
   * `planned` holds the budget's scheduled payments in the period (see [[planned]]).
   */
  def status(
      b: Budget,
      es: List[Entry],
      categories: List[Category],
      asOf: LocalDate,
      marks: Map[LocalDate, BudgetPeriodMark] = Map.empty,
      planned: List[ScheduledBill] = Nil
  ): Option[BudgetStatus] =
    Periods.periodOf(b, asOf).map { p =>
      val mark     = marks.get(p.from)
      val reset    = mark.exists(_.rolloverReset)
      val spent    = counted(b, es, p, categories).map(_.amountMinor).sum
      val rollover = if (!b.rollover || reset) 0L
      else Periods.previous(b, p).fold(0L)(prev =>
        (b.amountMinor - counted(b, es, prev, categories).map(_.amountMinor).sum).max(0L)
      )
      val available = b.amountMinor + rollover
      val remaining = available - spent
      val elapsed   = ChronoUnit.DAYS.between(p.from, asOf) + 1
      val daysLeft  = p.days - elapsed + 1
      val cats      = categories.map(c => c.id -> c).toMap
      val spentBy   =
        counted(b, es, p, categories).flatMap(e => e.categoryId.map(id => cats.get(id).flatMap(_.parentId).getOrElse(id) -> e.amountMinor))
          .groupMapReduce(_._1)(_._2)(_ + _)
      val limits             = b.categoryLimits.map(l => l.categoryId -> l.amountMinor).toMap
      val (bills, uncovered) = coverage(planned.filter(x => p.contains(x.due)), remaining)
      val catRows            = (spentBy.keySet ++ limits.keySet).toList.map { id =>
        LimitStatus(id, cats.get(id).fold("Uncategorized")(_.name), limits.get(id), spentBy.getOrElse(id, 0L))
      }.sortBy(-_.spentMinor)
      BudgetStatus(
        b.id,
        b.name,
        p,
        b.currency,
        b.amountMinor,
        rollover,
        available,
        spent,
        remaining,
        pct(BigDecimal(spent), BigDecimal(available)),
        daysLeft,
        if (daysLeft > 0) (remaining.max(0L)) / daysLeft else 0L,
        minor(BigDecimal(spent) / elapsed * p.days),
        spent > available,
        catRows,
        mark.flatMap(_.note),
        reset,
        pace(b, es, categories, p, asOf, available, spent, planned),
        bills,
        uncovered
      )
    }

  /** Marks which unpaid bills `remaining` still pays for, earliest first, and how much is missing for the rest. */
  private def coverage(planned: List[ScheduledBill], remaining: Long): (List[ScheduledBill], Long) = {
    val left            = remaining.max(0L)
    val (owed, checked) = planned.sortBy(x => (x.due, x.title: String)).foldLeft((0L, List.empty[ScheduledBill])) {
      case ((sum, acc), x) =>
        if (x.paid) (sum, x.copy(covered = true) :: acc)
        else (sum + x.amountMinor, x.copy(covered = sum + x.amountMinor <= left) :: acc)
    }
    (checked.reverse, (owed - left).max(0L))
  }

  /** How many of the period's days have passed, today included, as a share of all of them. */
  private def elapsedShare(p: Period, asOf: LocalDate): BigDecimal =
    BigDecimal((ChronoUnit.DAYS.between(p.from, asOf) + 1).max(0L).min(p.days)) / p.days

  /** Past periods whose spending can set the usual pace. */
  val PaceHistory = 3

  /** See [[Pace]]. Only for the period containing `asOf`, with something available to spend. */
  def pace(
      b: Budget,
      es: List[Entry],
      categories: List[Category],
      p: Period,
      asOf: LocalDate,
      available: Long,
      spent: Long,
      planned: List[ScheduledBill] = Nil
  ): Option[Pace] =
    Option.when(p.contains(asOf) && available > 0) {
      val share   = elapsedShare(p, asOf)
      val earlier = Iterator.iterate(Periods.previous(b, p))(_.flatMap(Periods.previous(b, _))).takeWhile(_.isDefined).flatten
        .take(PaceHistory).toList
      val shares = earlier.flatMap { q =>
        val in    = counted(b, es, q, categories)
        val total = in.map(_.amountMinor).sum
        Option.when(total > 0) {
          // The same share of q's days; the small epsilon keeps rounding from counting a whole extra day.
          val throughDay = (share * q.days - BigDecimal("1e-9")).setScale(0, RoundingMode.CEILING).toLong
          val byThen     = in.filter(e => ChronoUnit.DAYS.between(q.from, e.date) < throughDay).map(_.amountMinor).sum
          (BigDecimal(byThen) / total).max(0).min(1)
        }
      }
      val inPeriod           = planned.filter(x => p.contains(x.due))
      val plannedTotal       = inPeriod.map(_.amountMinor).sum
      val (source, expected) =
        if (shares.size >= 2) ("history", median(shares))
        else if (plannedTotal > 0) {
          val dueByNow = inPeriod.filter(!_.due.isAfter(asOf)).map(_.amountMinor).sum
          val rest     = BigDecimal((available - plannedTotal).max(0L)) * share
          ("schedule", ((BigDecimal(dueByNow) + rest) / available).min(1))
        } else ("even", share)
      val expectedMinor = minor(expected * available)
      Pace(
        source,
        (expected * 100).setScale(2, RoundingMode.HALF_EVEN),
        expectedMinor,
        (spent - expectedMinor).max(0L),
        spent > expectedMinor
      )
    }

  private def median(xs: List[BigDecimal]): BigDecimal = {
    val s = xs.sorted
    if (s.size % 2 == 1) s(s.size / 2) else (s(s.size / 2 - 1) + s(s.size / 2)) / 2
  }

  /**
   * `b`'s scheduled payments due in `p`, in its currency, by due date: the schedules of its kind on its wallets and
   * categories. A paid occurrence (in `paid`, by schedule and due date) counts even if the schedule has since been
   * paused; an unpaid one only while it is active and not yet passed over; a skipped one not at all.
   */
  def planned(
      b: Budget,
      schedules: List[Schedule],
      paid: Set[(ScheduleId, LocalDate)],
      p: Period,
      categories: List[Category],
      wallets: Map[WalletId, Wallet],
      fx: FxTable
  ): Either[BudgetError, List[ScheduledBill]] = {
    val kind     = if (b.income) TxKind.Income else TxKind.Expense
    val included = expand(b.categoryIds, categories)
    val excluded = expand(b.excludedCategoryIds, categories)
    val mine     = schedules.filter { s =>
      s.txKind == kind &&
      (b.walletIds.isEmpty || b.walletIds.contains(s.walletId)) &&
      (b.categoryIds.isEmpty || s.categoryId.exists(included.contains)) &&
      !s.categoryId.exists(excluded.contains)
    }
    mine.flatTraverse { s =>
      val ccy = wallets.get(s.walletId).fold(b.currency)(_.currency)
      Iterator.from(0).map(n => n -> Periods.due(s, n)).takeWhile { case (_, d) => d.exists(!_.isAfter(p.to)) }
        .collect { case (n, Some(d)) if p.contains(d) && (paid((s.id, d)) || (s.active && n >= s.nextIndex)) => d }.toList
        .traverse(d =>
          convert(fx, s.amountMinor, ccy, b.currency, d).map(a => ScheduledBill(s.id, s.title, d, a, paid((s.id, d)), covered = false))
        )
    }.map(_.sortBy(_.due))
  }

  /**
   * Spending in `p` under each of `tags`, as a share of those tags' spending and of income. A refund lowers its
   * tag's total; a transaction tagged with several of `tags` counts under each.
   */
  def byTag(es: List[Entry], p: Period, tags: List[Tag]): List[TagTotal] = {
    val in       = within(es, p)
    val income   = in.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum
    val spending = in.filter(_.kind == CategoryKind.Expense)
    val totals   = tags.map(t => t -> spending.filter(_.tags.contains(t.id)).map(_.amountMinor).sum)
    val all      = totals.map(_._2).sum
    totals.map { case (t, amt) =>
      val ofIncome = Option.when(income > 0)(pct(BigDecimal(amt), BigDecimal(income)))
      TagTotal(
        t.id,
        t.name,
        amt,
        pct(BigDecimal(amt), BigDecimal(all)),
        ofIncome,
        t.targetPct,
        (ofIncome, t.targetPct).mapN(_ > _)
      )
    }.sortBy(-_.amountMinor)
  }

  /** Spending in up to `periods` periods before the one containing `asOf`. */
  def averages(b: Budget, es: List[Entry], categories: List[Category], asOf: LocalDate, periods: Int): BudgetAverages = {
    val past = history(b, es, categories, asOf, periods + 1).drop(1).map(_._2)
    BudgetAverages(
      b.id,
      b.amountMinor,
      past.size,
      past.headOption,
      Option.when(past.nonEmpty)(minor(BigDecimal(past.sum) / past.size))
    )
  }

  /** Past periods (most recent first) with what was counted in each, for history charts. */
  def history(b: Budget, es: List[Entry], categories: List[Category], asOf: LocalDate, periods: Int): List[(Period, Long)] =
    Iterator.iterate(Periods.periodOf(b, asOf))(_.flatMap(Periods.previous(b, _))).takeWhile(_.isDefined).take(periods)
      .flatten.map(p => p -> counted(b, es, p, categories).map(_.amountMinor).sum).toList

  // ---- objectives ----

  /** `linked` are the objective's transactions with amounts already in its currency. */
  def objective(o: Objective, linked: List[(TxKind, Long)]): ObjectiveProgress = {
    val incoming                    = linked.collect { case (TxKind.Income, a) => a }.sum
    val outgoing                    = linked.collect { case (TxKind.Expense | TxKind.Transfer, a) => a }.sum
    val (principal, repaid, amount) = o.kind match {
      case ObjectiveKind.Goal     => (outgoing, incoming, outgoing - incoming)
      case ObjectiveKind.Lent     => (outgoing, incoming, outgoing - incoming)
      case ObjectiveKind.Borrowed => (incoming, outgoing, incoming - outgoing)
    }
    val (remaining, done) = o.kind match {
      case ObjectiveKind.Goal => ((o.targetMinor - amount).max(0L), pct(BigDecimal(amount), BigDecimal(o.targetMinor)))
      case _                  => (amount.max(0L), pct(BigDecimal(repaid), BigDecimal(principal)))
    }
    ObjectiveProgress(o, principal, repaid, amount, remaining, done.min(100), linked.size)
  }
}
