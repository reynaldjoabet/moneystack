package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.domain.*

import cats.syntax.all.*
import zio.*

import java.time.{LocalDate, YearMonth}

/**
 * Analysis over the wallets a user can see: totals, category breakdowns, trends, period comparison, cash flow,
 * balances and their history, logging streaks and monthly recaps. Amounts are in the requested currency. The
 * reports are the shared pure functions in `Reports`; this class loads what they read.
 */
final class InsightService(loader: Loader) {

  import InsightService.*

  /** Entries for a report that looks no further than `period`. */
  private def entries(
      user: UserId,
      period: Period,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, (Snapshot, List[Entry])] =
    loader.within(user, period).flatMap(snap => ZIO.fromEither(snap.entries(currency, wallets)).map(snap -> _))

  def summary(user: UserId, period: Period, currency: CurrencyCode, wallets: Option[List[WalletId]]): IO[BudgetError, Summary] =
    entries(user, period, currency, wallets).map((_, es) => Reports.summary(es, period, currency))

  def categories(
      user: UserId,
      period: Period,
      kind: CategoryKind,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, List[CategoryTotal]] =
    entries(user, period, currency, wallets).map((snap, es) => Reports.byCategory(es, period, kind, snap.categories))

  def trend(
      user: UserId,
      period: Period,
      bucket: Bucket,
      currency: CurrencyCode,
      wallets: Option[List[WalletId]]
  ): IO[BudgetError, List[TrendPoint]] =
    entries(user, period, currency, wallets).map((_, es) => Reports.trend(es, period, bucket))

  def compare(user: UserId, period: Period, currency: CurrencyCode): IO[BudgetError, List[CategoryChange]] =
    entries(user, Period(Reports.previousPeriod(period).from, period.to), currency, None)
      .map((snap, es) => Reports.compare(es, period, snap.categories))

  def cashflow(user: UserId, period: Period, currency: CurrencyCode): IO[BudgetError, List[FlowLink]] =
    entries(user, period, currency, None).map((snap, es) => Reports.cashflow(es, period, snap.categories))

  def balances(user: UserId, asOf: LocalDate, currency: CurrencyCode): IO[BudgetError, Balances] =
    loader.reference(user).flatMap { snap =>
      loader.moved(snap.wallets, asOf).flatMap { moved =>
        ZIO.fromEither(Reports.balances(snap.wallets, moved, asOf, snap.fx, currency))
          .map(bs => Balances(asOf, currency, bs, bs.map(_.baseMinor).sum))
      }
    }

  /** Total balance at each month end in the period, and at its end. */
  def balanceHistory(user: UserId, period: Period, currency: CurrencyCode): IO[BudgetError, List[(LocalDate, Long)]] =
    loader.reference(user).flatMap { snap =>
      val dates =
        (Iterator.iterate(YearMonth.from(period.from))(_.plusMonths(1)).takeWhile(!_.isAfter(YearMonth.from(period.to)))
          .map(_.atEndOfMonth).filter(!_.isAfter(period.to)).toList :+ period.to).distinct
      loader.movedByDay(snap.wallets, period.to).flatMap { days =>
        ZIO.fromEither(dates.traverse { d =>
          val moved = days.collect { case (w, day, delta) if !day.isAfter(d) => w -> delta }.groupMapReduce(_._1)(_._2)(_ + _)
          Reports.balances(snap.wallets, moved, d, snap.fx, currency).map(bs => d -> bs.map(_.baseMinor).sum)
        })
      }
    }

  def streak(user: UserId, today: LocalDate): UIO[Streak] = loader.loggedDays(user).map(Reports.streak(_, today))

  /**
   * Spending under each of `tags` (all of the user's when empty), as in [[Reports.byTag]]. With `transfers`, tagged
   * transfers count as spending too, such as money moved to savings.
   */
  def tags(user: UserId, period: Period, tags: List[TagId], currency: CurrencyCode, transfers: Boolean): IO[BudgetError, List[TagTotal]] =
    (loader.tags(user) <&> entries(user, period, currency, None)).flatMap { case (owned, (snap, entries)) =>
      val chosen = if (tags.isEmpty) owned else owned.filter(t => tags.contains(t.id))
      val moved  = if (transfers) Reports.transferEntries(snap.transactions, snap.walletsById, snap.fx, currency) else Right(Nil)
      ZIO.fromEither(moved.map(m => Reports.byTag(entries ++ m, period, chosen)))
    }

  def recap(user: UserId, month: YearMonth, currency: CurrencyCode): IO[BudgetError, Recap] =
    entries(user, Period(month.minusMonths(1).atDay(1), month.atEndOfMonth), currency, None)
      .map((snap, es) => Reports.recap(es, month, snap.categories, currency))
}

object InsightService {

  export moneystack.budget.api.InsightApi.*

  val layer: URLayer[Loader, InsightService] = ZLayer.derive[InsightService]
}
