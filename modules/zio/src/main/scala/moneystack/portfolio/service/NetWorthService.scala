package moneystack.portfolio.service

import moneystack.domain.*
import moneystack.portfolio.api.PortfolioApi.money
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.{Accounts, BalanceSheet, Market}

import zio.{Schedule as _, *}

import java.time.{LocalDate, YearMonth}

import Checks.*

/**
 * Everything owned less everything owed: investment accounts, property, vehicles and other assets (at the owner's
 * share), and amortising loans.
 */
final class NetWorthService(portfolio: PortfolioService, accounts: Accounts, market: Market, balanceSheet: BalanceSheet) {

  import NetWorthService.*

  def altAssets(owner: UserId): UIO[List[AltAsset]] = balanceSheet.assets(owner)

  def createAltAsset(owner: UserId, b: NewAltAsset): IO[PortfolioError, AltAsset] =
    for {
      _ <- check(b.purchasePrice >= 0 && b.acquisitionCosts.forall(_ >= 0), PortfolioError.InvalidInput("prices must not be negative"))
      _ <- check(
        (b.kind == AltAssetKind.Vehicle) == b.vehicleClass.isDefined,
        PortfolioError.InvalidInput("vehicles, and only vehicles, take a vehicle class")
      )
      _ <- check(
        b.ownershipBps.forall(o => o.value > 0 && o.value <= 10_000),
        PortfolioError.InvalidInput("ownership must be between 1 and 10000 bps")
      )
      id  <- uuid
      now <- Clock.instant
      a   <- balanceSheet.createAsset(AltAsset(
        AltAssetId.assume(id),
        owner,
        b.kind,
        b.name,
        b.currency,
        b.purchasePrice,
        b.purchaseDate,
        b.ownershipBps.getOrElse(Bps(10_000)),
        b.acquisitionCosts.getOrElse(BigDecimal(0)),
        b.vehicleClass,
        b.vehicleClass.map(_ => b.pace.getOrElse(DepreciationPace.Average)),
        b.notes,
        active = true,
        now
      ))
    } yield a

  def setAltAssetActive(owner: UserId, id: AltAssetId, active: Boolean): UIO[Option[AltAsset]] =
    balanceSheet.setAssetActive(owner, id, active)

  def addValuation(owner: UserId, v: AltValuation): IO[PortfolioError, AltValuation] =
    for {
      as <- balanceSheet.assets(owner)
      _  <- check(as.exists(_.id == v.assetId), PortfolioError.AltAssetNotFound(v.assetId))
      _  <- check(v.value >= 0, PortfolioError.InvalidInput("a valuation must not be negative"))
      _  <- balanceSheet.upsertValuation(v)
    } yield v

  def liabilities(owner: UserId): UIO[List[Liability]] = balanceSheet.liabilities(owner)

  def createLiability(owner: UserId, b: NewLiability): IO[PortfolioError, Liability] =
    for {
      _   <- check(b.principal > 0, PortfolioError.InvalidInput("the principal must be positive"))
      _   <- check(b.annualRate >= 0 && b.annualRate < 1, PortfolioError.InvalidInput("the annual rate is a fraction between 0 and 1"))
      _   <- check(b.termMonths >= 1 && b.termMonths <= 600, PortfolioError.InvalidInput("the term must be 1 to 600 months"))
      _   <- check(b.extraMonthlyPayment.forall(_ >= 0), PortfolioError.InvalidInput("extra payments must not be negative"))
      as  <- balanceSheet.assets(owner)
      _   <- ZIO.foreachDiscard(b.securedBy)(id => found(as.find(_.id == id), PortfolioError.AltAssetNotFound(id)))
      id  <- uuid
      now <- Clock.instant
      l   <- balanceSheet.createLiability(Liability(
        LiabilityId.assume(id),
        owner,
        b.kind,
        b.name,
        b.currency,
        b.principal,
        b.annualRate,
        b.termMonths,
        b.startDate,
        b.extraMonthlyPayment.getOrElse(BigDecimal(0)),
        b.securedBy,
        active = true,
        now,
        b.repayment.getOrElse(Repayment.Annuity)
      ))
    } yield l

  def setLiabilityActive(owner: UserId, id: LiabilityId, active: Boolean): UIO[Option[Liability]] =
    balanceSheet.setLiabilityActive(owner, id, active)

  def addStatement(owner: UserId, s: LiabilityStatement): IO[PortfolioError, LiabilityStatement] =
    for {
      ls <- balanceSheet.liabilities(owner)
      _  <- check(ls.exists(_.id == s.liabilityId), PortfolioError.LiabilityNotFound(s.liabilityId))
      _  <- check(s.balance >= 0, PortfolioError.InvalidInput("a balance must not be negative"))
      _  <- balanceSheet.upsertStatement(s)
    } yield s

  private def liability(owner: UserId, id: LiabilityId): IO[PortfolioError, Liability] =
    balanceSheet.liabilities(owner).flatMap(ls => found(ls.find(_.id == id), PortfolioError.LiabilityNotFound(id)))

  /** A loan's recorded payments, oldest first. */
  def payments(owner: UserId, id: LiabilityId): IO[PortfolioError, List[LoanPayment]] =
    liability(owner, id) *> balanceSheet.payments(owner).map(_.filter(_.liabilityId == id))

  /** Records a payment. From the first one on, the balance follows recorded payments instead of the schedule. */
  def addPayment(owner: UserId, id: LiabilityId, b: NewLoanPayment): IO[PortfolioError, LoanPayment] =
    for {
      l  <- liability(owner, id)
      _  <- check(!b.date.isBefore(l.startDate), PortfolioError.InvalidInput("the payment is before the loan starts"))
      ss <- balanceSheet.statements(owner)
      ps <- balanceSheet.payments(owner)
      owed = Amortization.owedBefore(l, ss.filter(_.liabilityId == id), b.date, ps.filter(_.liabilityId == id))
      parts <- found(
        Amortization.split(l, owed, b.amount, b.principal, b.interest, b.fees),
        PortfolioError.InvalidInput(
          s"principal, interest and fees must not be negative, add up to the amount, and pay at most the $owed owed"
        )
      )
      pid <- uuid
      now <- Clock.instant
      p   <- balanceSheet.addPayment(LoanPayment(LoanPaymentId.assume(pid), id, b.date, parts._1, parts._2, parts._3, now))
    } yield p

  def deletePayment(owner: UserId, id: LiabilityId, payment: LoanPaymentId): IO[PortfolioError, Unit] =
    balanceSheet.deletePayment(owner, id, payment).flatMap(ok => check(ok, PortfolioError.LoanPaymentNotFound(payment)))

  def schedule(owner: UserId, id: LiabilityId): IO[PortfolioError, Schedule] =
    liability(owner, id).map { l =>
      val rows = Amortization.forLiability(l)
      Schedule(
        l,
        Amortization.monthlyPayment(l),
        money(rows.map(_.interest).sum),
        rows.lastOption.map(_.date),
        rows
      )
    }

  private final case class Parts(
      alt: List[AltAsset],
      valuations: List[AltValuation],
      liabilities: List[Liability],
      statements: List[LiabilityStatement],
      payments: List[LoanPayment],
      fx: FxTable
  )

  /** Leaves out assets of the kinds in `without`. */
  private def parts(owner: UserId, without: Set[AltAssetKind]): UIO[Parts] =
    (balanceSheet.assets(owner) <&> balanceSheet.valuations(owner) <&> balanceSheet.liabilities(owner) <&>
      balanceSheet.statements(owner) <&> balanceSheet.payments(owner) <&> market.fxRates).map((a, v, l, s, ps, r) =>
      Parts(a.filter(a => a.active && !without(a.kind)), v, l.filter(_.active), s, ps, FxTable(r))
    )

  private def otherLines(p: Parts, base: CurrencyCode, date: LocalDate): IO[PortfolioError, (List[Line], List[Line])] =
    for {
      owned <- ZIO.foreach(p.alt)(a =>
        from(p.fx.convert(assetValue(a, p.valuations, date), a.currency, base, date)).map(v =>
          Line(a.id.value, a.name, a.kind.key, money(v))
        )
      )
      owed <- ZIO.foreach(p.liabilities)(l =>
        from(p.fx.convert(
          Amortization.balanceOn(l, p.statements.filter(_.liabilityId == l.id), date, p.payments.filter(_.liabilityId == l.id)),
          l.currency,
          base,
          date
        ))
          .map(v => Line(l.id.value, l.name, l.kind.key, money(v)))
      )
    } yield (owned.filter(_.value != 0), owed.filter(_.value != 0))

  /** Without the other assets of the kinds in `without`; the loans that paid for them stay. */
  def netWorth(owner: UserId, asOf: LocalDate, base: CurrencyCode, without: Set[AltAssetKind] = Set.empty): IO[PortfolioError, NetWorth] =
    for {
      values         <- portfolio.accountValues(owner, asOf, base)
      accts          <- accounts.list(owner)
      p              <- parts(owner, without)
      (owned, owing) <- otherLines(p, base, asOf)
    } yield {
      val acctLines = accts.filter(a => values.get(a.id).exists(_ != 0)).map(a => Line(a.id.value, a.name, a.kind.key, money(values(a.id))))
      val assets    = acctLines.map(_.value).sum + owned.map(_.value).sum
      val owed      = owing.map(_.value).sum
      NetWorth(asOf, base, acctLines, owned, owing, money(assets), money(owed), money(assets - owed))
    }

  /** Month-end points from `from` to `to`, plus `to` itself. */
  def history(
      owner: UserId,
      from: LocalDate,
      to: LocalDate,
      base: CurrencyCode,
      without: Set[AltAssetKind] = Set.empty
  ): IO[PortfolioError, List[Point]] =
    for {
      _      <- check(!from.isAfter(to), PortfolioError.InvalidPeriod(from, to))
      series <- portfolio.history(owner, None, from, to, base)
      p      <- parts(owner, without)
      dates =
        (Iterator.iterate(YearMonth.from(from))(_.plusMonths(1)).takeWhile(!_.isAfter(YearMonth.from(to)))
          .map(_.atEndOfMonth).filter(d => !d.isAfter(to)).toList :+ to).distinct
      byDate = series.map(d => d.date -> d.total).toMap
      points <- ZIO.foreach(dates) { d =>
        otherLines(p, base, d).map { (owned, owing) =>
          val inv = byDate.getOrElse(d, BigDecimal(0))
          val oth = owned.map(_.value).sum
          val lia = owing.map(_.value).sum
          Point(d, money(inv), money(oth), money(lia), money(inv + oth - lia))
        }
      }
    } yield points
}

object NetWorthService {

  export moneystack.portfolio.api.NetWorthApi.*

  val layer: URLayer[PortfolioService & Accounts & Market & BalanceSheet, NetWorthService] = ZLayer.derive[NetWorthService]
}
