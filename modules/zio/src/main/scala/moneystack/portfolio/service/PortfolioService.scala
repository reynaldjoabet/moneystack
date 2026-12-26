package moneystack.portfolio.service

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.domain.Quote // not the root app's moneystack.domain.Quote
import moneystack.portfolio.db.{Accounts, Activities, Market, Plans}

import zio.{Scope as _, *}

import java.time.{Instant, LocalDate}
import java.util.UUID

import Checks.*

/**
 * Investment tracking: accounts, the shared instrument catalogue and market data, activities (validated by replaying
 * the account), CSV import, and the read models: holdings, value history, performance, income, realised gains,
 * allocation, rebalancing and contribution limits. Every read is scoped to the owner and expressed in a base currency
 * of the caller's choice. The same rules as the cats app's `PortfolioService`.
 */
final class PortfolioService(accountsRepo: Accounts, market: Market, activityRepo: Activities, plans: Plans) {

  import PortfolioService.*

  // ---- accounts ----

  def accounts(owner: UserId): UIO[List[InvestmentAccount]] = accountsRepo.list(owner)

  def createAccount(owner: UserId, b: NewAccount): UIO[InvestmentAccount] =
    for {
      id  <- uuid
      now <- Clock.instant
      a   <- accountsRepo.create(InvestmentAccount(
        InvestmentAccountId.assume(id),
        owner,
        b.name,
        b.kind,
        b.tracking.getOrElse(Tracking.Activities),
        b.currency,
        b.group,
        active = true,
        now
      ))
    } yield a

  def setAccountActive(owner: UserId, id: InvestmentAccountId, active: Boolean): UIO[Option[InvestmentAccount]] =
    accountsRepo.setActive(owner, id, active)

  def recordBalance(owner: UserId, s: BalanceSnapshot): IO[PortfolioError, BalanceSnapshot] =
    for {
      a <- owned(owner, s.accountId)
      _ <- check(a.tracking == Tracking.Balances, PortfolioError.WrongTracking(a.id, "balances"))
      _ <- accountsRepo.upsertSnapshot(s)
    } yield s

  private def owned(owner: UserId, id: InvestmentAccountId): IO[PortfolioError, InvestmentAccount] =
    accountsRepo.list(owner).flatMap(all => found(all.find(_.id == id), PortfolioError.AccountNotFound(id)))

  // ---- market data ----

  def assets: UIO[List[Asset]] = market.assets

  // ---- watchlist ----

  /** The assets `owner` follows, with their latest price up to `today`. */
  def watchlist(owner: UserId, today: LocalDate): UIO[List[WatchedAsset]] =
    for {
      ws <- market.watchlist(owner)
      qs <- market.recentQuotes(ws.map(_._1.id), today, 2)
    } yield ws.map((a, since) => watched(a, since, qs))

  def watch(owner: UserId, id: AssetId): IO[PortfolioError, Unit] =
    Clock.instant.flatMap(market.watch(owner, id, _)).flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  def unwatch(owner: UserId, id: AssetId): IO[PortfolioError, Unit] =
    market.unwatch(owner, id).flatMap(ok => check(ok, PortfolioError.AssetNotFound(id)))

  def createAsset(b: NewAsset): IO[PortfolioError, Asset] =
    for {
      id      <- uuid
      now     <- Clock.instant
      created <- market.createAsset(Asset(AssetId.assume(id), b.symbol, b.name, b.kind, b.currency, now))
      a       <- found(created, PortfolioError.DuplicateSymbol(b.symbol))
    } yield a

  def classify(asset: AssetId, taxonomy: Taxonomy, categories: List[(Title, Bps)]): IO[PortfolioError, List[Classification]] =
    for {
      all <- market.assets
      _   <- check(all.exists(_.id == asset), PortfolioError.AssetNotFound(asset))
      _   <- check(
        categories.map(_._2.value).sum <= 10_000 && !categories.exists(_._2.value == 0),
        PortfolioError.InvalidTargets("category weights must be positive and total at most 10000 bps")
      )
      _ <- check(categories.map(_._1).distinct.size == categories.size, PortfolioError.InvalidTargets("each category may appear once"))
      cs = categories.map((c, w) => Classification(asset, taxonomy, c, w))
      _ <- market.classify(asset, taxonomy, cs)
    } yield cs

  def addQuotes(qs: List[Quote]): IO[PortfolioError, Int] =
    for {
      all <- market.assets
      _   <- ZIO.foreachDiscard(qs.map(_.assetId).find(id => !all.exists(_.id == id)))(missing =>
        ZIO.fail(PortfolioError.AssetNotFound(missing))
      )
      _ <- check(!qs.exists(_.close < 0), PortfolioError.InvalidInput("prices must not be negative"))
      _ <- market.upsertQuotes(qs)
    } yield qs.size

  def addFxRates(rs: List[FxRate]): IO[PortfolioError, Int] =
    check(
      !rs.exists(r => r.from == r.to || r.rate <= 0),
      PortfolioError.InvalidInput("rates need two different currencies and a positive rate")
    ) *> market.upsertFx(rs).as(rs.size)

  // ---- loading ----

  /**
   * The owner's accounts (optionally a subset), their data, and the pricing context in `base`. `valuedOn` is the one
   * date a caller values positions on, if it only needs one: its latest prices are then enough.
   */
  private def load(
      owner: UserId,
      subset: Option[List[InvestmentAccountId]],
      base: CurrencyCode,
      valuedOn: Option[LocalDate] = None
  ): IO[PortfolioError, (Scope, Engine.Context)] =
    for {
      all    <- accountsRepo.list(owner)
      chosen <-
        subset.fold(ZIO.succeed(all))(ids => ZIO.foreach(ids)(id => found(all.find(_.id == id), PortfolioError.AccountNotFound(id))))
      ids = chosen.map(_.id)
      (acts, snaps, catalogue, rates) <- activityRepo.forAccounts(ids) <&> accountsRepo.snapshots(ids) <&> market.assets <&> market.fxRates
      held = acts.flatMap(_.assetId).distinct
      quotes <- valuedOn.filterNot(_ => acts.exists(Engine.needsQuoteHistory)).fold(market.quotes(held))(market.latestQuotes(held, _))
    } yield (
      Scope(chosen, acts.groupBy(_.accountId), snaps.groupBy(_.accountId)),
      Engine.Context(catalogue.map(a => a.id -> a).toMap, PriceTable(quotes), FxTable(rates), base)
    )

  private def books(scope: Scope, ctx: Engine.Context, asOf: LocalDate): IO[PortfolioError, List[Book]] =
    ZIO.foreach(scope.accounts.filter(_.tracking == Tracking.Activities))(a =>
      from(Engine.replay(a.id, scope.activities.getOrElse(a.id, Nil).filter(!_.date.isAfter(asOf)), ctx))
    )

  // ---- activities ----

  def activities(owner: UserId, account: Option[InvestmentAccountId], from: LocalDate, to: LocalDate): UIO[List[Activity]] =
    accountsRepo.list(owner).flatMap { all =>
      val ids = account.fold(all.map(_.id))(id => all.filter(_.id == id).map(_.id))
      activityRepo.forAccounts(ids).map(
        _.filter(a => !a.date.isBefore(from) && !a.date.isAfter(to)).sortBy(a => (a.date, a.createdAt)).reverse
      )
    }

  private def build(owner: UserId, id: ActivityId, b: NewActivity, createdAt: Instant): IO[PortfolioError, Activity] =
    for {
      acct  <- owned(owner, b.accountId)
      _     <- check(acct.tracking == Tracking.Activities, PortfolioError.WrongTracking(acct.id, "activities"))
      _     <- check(acct.active, PortfolioError.InvalidActivity("the account is inactive"))
      _     <- ZIO.foreachDiscard(b.counterAccountId)(owned(owner, _))
      asset <- (b.assetId, b.symbol) match {
        case (Some(a), _)    => ZIO.some(a)
        case (None, Some(s)) =>
          market.assetBySymbol(s).flatMap(a => found(a, PortfolioError.InvalidActivity(s"unknown symbol ${s}"))).map(a => Some(a.id))
        case (None, None) => ZIO.none
      }
    } yield Activity(
      id,
      b.accountId,
      asset,
      b.kind,
      b.date,
      b.quantity,
      b.unitPrice,
      b.amount,
      b.fee.getOrElse(BigDecimal(0)),
      b.currency,
      b.external.getOrElse(false),
      b.counterAccountId,
      b.note,
      None,
      createdAt
    )

  /** Replays the account with `change` applied, so an edit can't leave a later sale unbacked. */
  private def checkReplay(owner: UserId, account: InvestmentAccountId, change: List[Activity] => List[Activity]): IO[PortfolioError, Unit] =
    load(owner, Some(List(account)), CurrencyCode.USD).flatMap { (scope, ctx) =>
      // Validation is about quantities, not values, so missing FX rates must not block it.
      from(Engine.replay(account, change(scope.activities.getOrElse(account, Nil)), ctx.copy(fx = FxTable.unity))).unit
    }

  def addActivity(owner: UserId, b: NewActivity): IO[PortfolioError, Activity] =
    for {
      id  <- uuid
      now <- Clock.instant
      a   <- build(owner, ActivityId.assume(id), b, now)
      _   <- checkReplay(owner, a.accountId, _ :+ a)
      out <- activityRepo.insert(a)
    } yield out

  def updateActivity(owner: UserId, id: ActivityId, b: NewActivity): IO[PortfolioError, Activity] =
    for {
      existing <- findActivity(owner, id)
      built    <- build(owner, id, b, existing.createdAt)
      a = built.copy(importKey = existing.importKey)
      _       <- check(a.accountId == existing.accountId, PortfolioError.InvalidActivity("an activity can't move between accounts"))
      _       <- checkReplay(owner, a.accountId, _.map(x => if (x.id == id) a else x))
      written <- activityRepo.replace(a)
      out     <- found(written, PortfolioError.ActivityNotFound(id))
    } yield out

  def deleteActivity(owner: UserId, id: ActivityId): IO[PortfolioError, Unit] =
    for {
      existing <- findActivity(owner, id)
      _        <- checkReplay(owner, existing.accountId, _.filterNot(_.id == id))
      _        <- activityRepo.delete(id, existing.accountId)
    } yield ()

  private def findActivity(owner: UserId, id: ActivityId): IO[PortfolioError, Activity] =
    accountsRepo.list(owner).flatMap(as => activityRepo.forAccounts(as.map(_.id)))
      .flatMap(all => found(all.find(_.id == id), PortfolioError.ActivityNotFound(id)))

  def importCsv(owner: UserId, account: InvestmentAccountId, csv: String, dryRun: Boolean): IO[PortfolioError, ImportReport] = {
    val parsed = CsvImport.parse(csv)
    for {
      acct  <- owned(owner, account)
      _     <- check(acct.tracking == Tracking.Activities, PortfolioError.WrongTracking(acct.id, "activities"))
      _     <- check(parsed.errors.isEmpty, PortfolioError.ImportFailed(parsed.errors))
      known <- market.assets
      symbols = parsed.rows.flatMap(r => r.symbol.map(_ -> r.currency)).distinctBy(_._1)
      missing = symbols.filterNot(s => known.exists(_.symbol == s._1))
      now     <- Clock.instant
      created <-
        if (dryRun)
          ZIO.succeed(missing.map((s, c) =>
            Asset(AssetId.assume(UUID.nameUUIDFromBytes(s.getBytes)), s, Title.assume(s), AssetKind.Other, c, now)
          ))
        else ZIO.foreach(missing)((s, c) => createAsset(NewAsset(s, Title.assume(s), AssetKind.Other, c)))
      catalogue = known ++ created
      bySymbol  = catalogue.map(a => (a.symbol: String) -> a.id).toMap
      rows <- ZIO.foreach(parsed.rows)(r =>
        uuid.map(id =>
          Activity(
            ActivityId.assume(id),
            account,
            r.symbol.flatMap(s => bySymbol.get(s)),
            r.kind,
            r.date,
            r.quantity,
            r.unitPrice,
            r.amount,
            r.fee,
            r.currency,
            r.external,
            None,
            r.note,
            Some(r.key(account)),
            now
          )
        )
      )
      existing <- activityRepo.forAccounts(List(account))
      fresh = rows.filterNot(r => existing.exists(_.importKey == r.importKey)).distinctBy(_.importKey)
      _        <- ZIO.foreachDiscard(fresh)(a => from(Engine.validate(a, catalogue.map(x => x.id -> x).toMap)))
      _        <- checkReplay(owner, account, _ ++ fresh).unless(dryRun)
      inserted <- if (dryRun) ZIO.succeed(fresh) else activityRepo.insertImported(fresh)
    } yield ImportReport(parsed.rows.size, inserted.size, parsed.rows.size - inserted.size, missing.map(_._1), Nil)
  }

  // ---- read models ----

  def holdings(
      owner: UserId,
      accounts: Option[List[InvestmentAccountId]],
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, Holdings] =
    for {
      (scope, ctx) <- load(owner, accounts, base, Some(asOf))
      bs           <- books(scope, ctx, asOf)
      hs           <- from(Valuation.holdings(bs, ctx, asOf))
      day          <- from(Valuation.series(scope, ctx, asOf, asOf))
    } yield {
      val inv   = hs.map(_.marketValueBase).sum
      val total = day.lastOption.fold(BigDecimal(0))(_.total)
      Holdings(
        asOf,
        base,
        hs,
        money(total - inv),
        money(inv),
        money(total),
        money(hs.map(_.costBase).sum),
        money(hs.map(_.unrealizedBase).sum)
      )
    }

  def history(
      owner: UserId,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[DailyValue]] =
    for {
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      series       <- Checks.from(Valuation.series(scope, ctx, from, to))
    } yield series

  def performance(
      owner: UserId,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, PerformanceReport] =
    history(owner, accounts, from, to, base).map(s => PerformanceReport(base, Performance.measure(s), Performance.curve(s)))

  def income(
      owner: UserId,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, IncomeSummary] =
    for {
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      bs           <- books(scope, ctx, LocalDate.MAX)
    } yield Analytics.income(bs.flatMap(_.income), from, to, to)

  def realized(
      owner: UserId,
      accounts: Option[List[InvestmentAccountId]],
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, RealizedReport] =
    for {
      _            <- period(from, to)
      (scope, ctx) <- load(owner, accounts, base)
      bs           <- books(scope, ctx, to)
    } yield {
      val ds = bs.flatMap(_.disposals).filter(d => !d.date.isBefore(from)).sortBy(_.date)
      RealizedReport(base, ds, money(ds.map(_.proceedsBase).sum), money(ds.map(_.costBase).sum), money(ds.map(_.realizedBase).sum))
    }

  /** Each account's total value on `asOf`, in base currency. */
  def accountValues(owner: UserId, asOf: LocalDate, base: CurrencyCode): IO[PortfolioError, Map[InvestmentAccountId, BigDecimal]] =
    load(owner, None, base, Some(asOf)).flatMap { (scope, ctx) =>
      ZIO.foreach(scope.accounts)(a =>
        from(Valuation.series(Scope(List(a), scope.activities, scope.snapshots), ctx, asOf, asOf))
          .map(s => a.id -> s.lastOption.fold(BigDecimal(0))(_.total))
      ).map(_.toMap)
    }

  // ---- allocation ----

  private def slices(owner: UserId, taxonomy: String, asOf: LocalDate, base: CurrencyCode): IO[PortfolioError, List[Slice]] =
    (holdings(owner, None, asOf, base) <&> market.classifications).map((h, cs) => Analytics.allocation(h.positions, h.cash, taxonomy, cs))

  def allocation(owner: UserId, taxonomy: String, asOf: LocalDate, base: CurrencyCode): IO[PortfolioError, List[Slice]] =
    slices(owner, taxonomy, asOf, base)

  def setTargets(owner: UserId, taxonomy: Taxonomy, targets: List[(Title, Bps)]): IO[PortfolioError, List[AllocationTarget]] =
    for {
      _  <- from(Analytics.validateTargets(targets.map((c, w) => (c: String) -> (w.value: Int))))
      ts <- ZIO.foreach(targets)((c, w) => uuid.map(id => AllocationTarget(TargetId.assume(id), owner, taxonomy, c, w)))
      _  <- plans.setTargets(owner, taxonomy, ts)
    } yield ts

  def drift(owner: UserId, taxonomy: Taxonomy, asOf: LocalDate, base: CurrencyCode): IO[PortfolioError, List[DriftRow]] =
    (slices(owner, taxonomy.value, asOf, base) <&> plans.targets(owner, taxonomy)).map(Analytics.drift)

  def rebalance(
      owner: UserId,
      taxonomy: Taxonomy,
      newCash: BigDecimal,
      mode: RebalanceMode,
      asOf: LocalDate,
      base: CurrencyCode
  ): IO[PortfolioError, List[RebalanceRow]] =
    for {
      _  <- check(newCash >= 0, PortfolioError.InvalidInput("new cash must not be negative"))
      s  <- slices(owner, taxonomy.value, asOf, base)
      ts <- plans.targets(owner, taxonomy)
      _  <- check(ts.nonEmpty, PortfolioError.InvalidTargets(s"no targets set for ${taxonomy.value}"))
    } yield Analytics.rebalance(s, ts, newCash, mode)

  // ---- contribution limits ----

  def createLimit(owner: UserId, b: NewLimit): IO[PortfolioError, ContributionLimit] =
    for {
      _   <- check(b.limitAmount > 0, PortfolioError.InvalidInput("the limit must be positive"))
      _   <- check(b.accountIds.nonEmpty, PortfolioError.InvalidInput("a limit needs at least one account"))
      all <- accountsRepo.list(owner)
      _   <- ZIO.foreachDiscard(b.accountIds.distinct)(id => found(all.find(_.id == id), PortfolioError.AccountNotFound(id)))
      id  <- uuid
      out <- plans.createLimit(
        ContributionLimit(
          LimitId.assume(id),
          owner,
          b.name,
          b.year,
          b.limitAmount,
          b.currency,
          b.accountIds.distinct,
          b.startDate,
          b.endDate
        )
      )
    } yield out

  def deleteLimit(owner: UserId, id: LimitId): IO[PortfolioError, Unit] =
    plans.deleteLimit(owner, id).flatMap(deleted => check(deleted, PortfolioError.LimitNotFound(id)))

  def limits(owner: UserId, base: CurrencyCode): IO[PortfolioError, List[LimitProgress]] =
    for {
      ls           <- plans.limits(owner)
      (scope, ctx) <- load(owner, None, base)
      bs           <- books(scope, ctx, LocalDate.MAX)
      out          <- ZIO.foreach(ls)(l => from(Analytics.limitProgress(l, bs, ctx.fx, base)))
    } yield out

  private def period(from: LocalDate, to: LocalDate): IO[PortfolioError, Unit] =
    check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))
}

object PortfolioService {

  export moneystack.portfolio.api.PortfolioApi.*

  val layer: URLayer[Accounts & Market & Activities & Plans, PortfolioService] = ZLayer.derive[PortfolioService]
}
