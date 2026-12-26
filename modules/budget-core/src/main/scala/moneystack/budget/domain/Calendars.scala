package moneystack.budget.domain

import moneystack.domain.*
import moneystack.platform.FxTable

import cats.syntax.all.*

import java.time.LocalDate

/** An unpaid scheduled payment, in its wallet's currency. */
final case class CalendarPayment(
    scheduleId: ScheduleId,
    title: Title,
    walletId: WalletId,
    txKind: TxKind,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode
)

/** A day's recorded income and spending, what is planned for it, and the balance of all wallets as it ends. */
final case class CalendarDay(
    date: LocalDate,
    incomeMinor: Long,
    expenseMinor: Long,
    transactions: Int,
    planned: List[CalendarPayment],
    balanceMinor: Long
)

/** The first day a cash wallet is expected to end below zero, in its own currency, and the largest payment that day. */
final case class LowBalance(
    walletId: WalletId,
    name: Title,
    currency: CurrencyCode,
    date: LocalDate,
    balanceMinor: Long,
    causedBy: Option[CalendarPayment]
)

/** `expected...` add up the planned payments in the period; `closingBalanceMinor` is the balance as it ends. */
final case class BudgetCalendar(
    period: Period,
    currency: CurrencyCode,
    days: List[CalendarDay],
    lowBalances: List[LowBalance],
    expectedIncomeMinor: Long,
    expectedExpenseMinor: Long,
    closingBalanceMinor: Long
)

object Calendars {

  /** The longest calendar, in days. */
  val MaxDays = 366

  /** An unpaid payment this many days late still counts as coming; an older one doesn't, as it was likely paid elsewhere. */
  val OverdueDays = 30

  /** Wallets that can't go below zero; credit cards and loans do so normally. */
  private val CashKinds = Set(WalletKind.Cash, WalletKind.Checking, WalletKind.Savings)

  /**
   * `movements` are what transactions moved in or out of each of `wallets` per day, from the beginning to the end of
   * `p`. Planned payments change balances from tomorrow on: today's balance is what the user has now, so a payment
   * due today or overdue counts tomorrow.
   */
  def build(
      wallets: List[Wallet],
      movements: List[(WalletId, LocalDate, Long)],
      schedules: List[Schedule],
      entries: List[Entry],
      p: Period,
      today: LocalDate,
      fx: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, BudgetCalendar] = {
    val byId    = wallets.map(w => w.id -> w).toMap
    val planned = schedules.flatMap(s =>
      byId.get(s.walletId).toList.flatMap(w =>
        Periods.occurrences(s, today.minusDays(OverdueDays.toLong), p.to).map((_, due) =>
          CalendarPayment(s.id, s.title, s.walletId, s.txKind, due, s.amountMinor, w.currency)
        )
      )
    )
    def signed(x: CalendarPayment) = if (x.txKind == TxKind.Income) x.amountMinor else -x.amountMinor
    val tomorrow                   = today.plusDays(1)
    val expected                   = planned.groupBy(x => if (x.due.isAfter(today)) x.due else tomorrow)
    val changes                    = (movements ++ expected.toList.flatMap((day, xs) => xs.map(x => (x.walletId, day, signed(x)))))
      .groupMapReduce(m => (m._1, m._2))(_._3)(_ + _)
    val changesOf = changes.toList.groupMap(_._1._1) { case ((_, day), delta) => day -> delta }

    /** Each wallet's balance at the end of every day from `from` to the end of the period. */
    def balances(from: LocalDate): Map[WalletId, List[(LocalDate, Long)]] =
      wallets.map { w =>
        val mine    = changesOf.getOrElse(w.id, Nil).toMap
        val opening = w.openingBalanceMinor + mine.collect { case (day, delta) if day.isBefore(from) => delta }.sum
        w.id -> daysOf(Period(from, p.to)).scanLeft((from, opening)) { case ((_, b), day) => (day, b + mine.getOrElse(day, 0L)) }.drop(1)
      }.toMap

    val lows =
      if (p.to.isBefore(tomorrow)) Nil
      else {
        val ahead = balances(today)
        wallets.filter(w => CashKinds(w.kind)).flatMap { w =>
          val days = ahead(w.id)
          Option.when(days.headOption.exists(_._2 >= 0))(days.find(_._2 < 0)).flatten.map { (day, balance) =>
            val cause =
              expected.getOrElse(day, Nil).filter(x => x.walletId == w.id && x.txKind == TxKind.Expense).maxByOption(_.amountMinor)
            LowBalance(w.id, w.name, w.currency, day, balance, cause)
          }
        }.sortBy(_.date)
      }

    val inPeriod   = planned.filter(x => p.contains(x.due)).groupBy(_.due)
    val entriesOn  = entries.groupBy(_.date)
    val perWallet  = balances(p.from)
    val byCurrency = wallets.groupBy(_.currency).toList
    // One sum per currency and day, so that each day is converted once per currency.
    val totals = byCurrency.map((ccy, ws) => ccy -> ws.flatMap(w => perWallet(w.id)).groupMapReduce(_._1)(_._2)(_ + _))
    for {
      days <- daysOf(p).traverse { day =>
        totals.traverse((ccy, sums) => Reports.convert(fx, sums.getOrElse(day, 0L), ccy, currency, day)).map { ofDay =>
          val es = entriesOn.getOrElse(day, Nil)
          CalendarDay(
            day,
            es.filter(_.kind == CategoryKind.Income).map(_.amountMinor).sum,
            es.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum,
            es.map(_.txId).distinct.size,
            inPeriod.getOrElse(day, Nil).sortBy(x => (x.title: String, x.scheduleId.value)),
            ofDay.sum
          )
        }
      }
      converted <- inPeriod.values.flatten.toList.traverse(x =>
        Reports.convert(fx, x.amountMinor, x.currency, currency, x.due).map(x.txKind -> _)
      )
    } yield BudgetCalendar(
      p,
      currency,
      days,
      lows,
      converted.collect { case (TxKind.Income, a) => a }.sum,
      converted.collect { case (TxKind.Expense, a) => a }.sum,
      days.lastOption.fold(0L)(_.balanceMinor)
    )
  }

  private def daysOf(p: Period): List[LocalDate] =
    Iterator.iterate(p.from)(_.plusDays(1)).takeWhile(!_.isAfter(p.to)).toList
}
