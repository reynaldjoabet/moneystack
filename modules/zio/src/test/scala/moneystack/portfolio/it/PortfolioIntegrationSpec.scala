package moneystack.portfolio.it

import moneystack.domain.{Bps, CurrencyCode, Title, UserId}
import moneystack.it.TestApp
import moneystack.portfolio.PortfolioModule
import moneystack.portfolio.domain.*
import moneystack.portfolio.service.PortfolioService.{NewAccount, NewActivity, NewAsset}

import zio.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** The portfolio module over Postgres: activities replayed into holdings, imports once, and owners kept apart. */
object PortfolioIntegrationSpec extends ZIOSpecDefault {

  private val usd                 = CurrencyCode.USD
  private val eur                 = CurrencyCode.EUR
  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)
  private def newUser             = UserId.assume(UUID.randomUUID())

  private val pf = ZIO.serviceWith[PortfolioModule](_.portfolio)

  private def account(owner: UserId, name: Title) =
    pf.flatMap(_.createAccount(owner, NewAccount(name, AccountKind.Brokerage, Some(Tracking.Activities), usd, None)))

  private def asset(sym: Symbol, kind: AssetKind, ccy: CurrencyCode) =
    pf.flatMap(_.createAsset(NewAsset(sym, Title("Asset"), kind, ccy)))

  private def activity(
      acct: InvestmentAccount,
      kind: ActivityType,
      date: LocalDate,
      asset: Option[Asset] = None,
      qty: Option[String] = None,
      price: Option[String] = None,
      amount: Option[String] = None,
      fee: Option[String] = None
  ) =
    NewActivity(
      acct.id,
      asset.map(_.id),
      None,
      kind,
      date,
      qty.map(BigDecimal(_)),
      price.map(BigDecimal(_)),
      amount.map(BigDecimal(_)),
      fee.map(BigDecimal(_)),
      asset.fold(usd)(_.currency),
      None,
      None,
      None
    )

  private val csv =
    """date,type,symbol,quantity,unit_price,amount,currency
      |2026-03-01,deposit,,,,5000,USD
      |2026-03-02,buy,NVDA,10,120,,USD
      |2026-03-03,dividend,NVDA,,,4,USD
      |""".stripMargin

  def spec = suite("portfolio, over Postgres")(
    test("a brokerage account end to end: activities, holdings, performance, income, realised gains, allocation") {
      val me = newUser
      for {
        p    <- pf
        acct <- account(me, Title("Brokerage"))
        aapl <- asset(Symbol("AAPL"), AssetKind.Equity, usd)
        vwce <- asset(Symbol("VWCE.DE"), AssetKind.Etf, eur)
        _    <- p.classify(vwce.id, Taxonomy.Region, List(Title("US") -> Bps(6000), Title("Europe") -> Bps(4000)))
        _    <- p.addFxRates(List(FxRate(eur, usd, d(1, 1), BigDecimal("1.10"))))
        _    <- p.addQuotes(List(
          Quote(aapl.id, d(1, 2), BigDecimal(150)),
          Quote(aapl.id, d(1, 31), BigDecimal(180)),
          Quote(vwce.id, d(1, 3), BigDecimal(100)),
          Quote(vwce.id, d(1, 31), BigDecimal(110))
        ))
        _    <- p.addActivity(me, activity(acct, ActivityType.Deposit, d(1, 1), amount = Some("10000")))
        _    <- p.addActivity(me, activity(acct, ActivityType.Buy, d(1, 2), Some(aapl), Some("20"), Some("150"), fee = Some("1")))
        _    <- p.addActivity(me, activity(acct, ActivityType.Buy, d(1, 3), Some(vwce), Some("30"), Some("100")))
        _    <- p.addActivity(me, activity(acct, ActivityType.Sell, d(1, 20), Some(aapl), Some("5"), Some("170")))
        _    <- p.addActivity(me, activity(acct, ActivityType.Dividend, d(1, 25), Some(aapl), amount = Some("12")))
        over <- p.addActivity(me, activity(acct, ActivityType.Sell, d(1, 26), Some(aapl), Some("100"), Some("170"))).flip
        hold <- p.holdings(me, None, d(1, 31), usd)
        perf <- p.performance(me, None, d(1, 1), d(1, 31), usd)
        inc  <- p.income(me, None, d(1, 1), d(1, 31), usd)
        real <- p.realized(me, None, d(1, 1), d(1, 31), usd)
        reg  <- p.allocation(me, "region", d(1, 31), usd)
      } yield {
        val aaplRow = hold.positions.find(_.assetId == aapl.id)
        val vwceRow = hold.positions.find(_.assetId == vwce.id)
        assertTrue(
          over match {
            case PortfolioError.InsufficientQuantity(_, _, _, _) => true
            case _                                               => false
          },
          aaplRow.map(_.quantity).contains(BigDecimal(15)),
          aaplRow.map(_.marketValueBase).contains(BigDecimal("2700.00")),
          vwceRow.map(_.marketValueBase).contains(BigDecimal("3630.00")), // 30 x 110 x 1.10
          vwceRow.map(_.costBase).contains(BigDecimal("3300.00")),
          hold.total == BigDecimal("10891.00"),
          hold.cash == BigDecimal("4561.00"),
          perf.returns.exists(r => r.netFlows == BigDecimal("0.00") && r.twr > 0),
          inc.dividends == BigDecimal("12.00"),
          real.realizedBase == BigDecimal("99.75"), // 850 - 5/20 of 3,001
          reg.find(_.category == "US").map(_.value).contains(BigDecimal("2178.00"))
        )
      }
    },
    test("refused: an edit or delete that would leave a later sale without its shares") {
      val me = newUser
      for {
        p    <- pf
        acct <- account(me, Title("Edits"))
        msft <- asset(Symbol("MSFT"), AssetKind.Equity, usd)
        buy  <- p.addActivity(me, activity(acct, ActivityType.Buy, d(2, 1), Some(msft), Some("10"), Some("400")))
        _    <- p.addActivity(me, activity(acct, ActivityType.Sell, d(2, 5), Some(msft), Some("8"), Some("410")))
        del  <- p.deleteActivity(me, buy.id).flip
        less <- p.updateActivity(me, buy.id, activity(acct, ActivityType.Buy, d(2, 1), Some(msft), Some("5"), Some("400"))).flip
        upd  <- p.updateActivity(me, buy.id, activity(acct, ActivityType.Buy, d(2, 1), Some(msft), Some("12"), Some("390")))
        hold <- p.holdings(me, Some(List(acct.id)), d(2, 28), usd)
      } yield assertTrue(
        List(del, less).forall {
          case PortfolioError.InsufficientQuantity(_, _, _, _) => true
          case _                                               => false
        },
        upd.quantity.contains(BigDecimal(12)),
        hold.positions.map(_.quantity) == List(BigDecimal(4))
      )
    },
    test("CSV import creates unknown assets and is idempotent") {
      val me = newUser
      for {
        p      <- pf
        acct   <- account(me, Title("Imported"))
        dry    <- p.importCsv(me, acct.id, csv, dryRun = true)
        first  <- p.importCsv(me, acct.id, csv, dryRun = false)
        second <- p.importCsv(me, acct.id, csv, dryRun = false)
        acts   <- p.activities(me, Some(acct.id), d(1, 1), d(12, 31))
        bad    <- p.importCsv(me, acct.id, "date,type\n2026-01-01,buy", dryRun = false).flip
      } yield assertTrue(
        (dry.imported, dry.createdAssets.map(s => s.value: String)) == (3, List("NVDA")),
        first.imported == 3,
        (second.imported, second.duplicates) == (0, 3),
        acts.size == 3,
        bad match {
          case PortfolioError.ImportFailed(_) => true
          case _                              => false
        }
      )
    },
    test("refused: the same CSV imported by requests at the same moment is kept once") {
      val me = newUser
      for {
        p       <- pf
        acct    <- account(me, Title("Raced import"))
        reports <- ZIO.foreachPar(1 to 4)(_ => p.importCsv(me, acct.id, csv, dryRun = false).either)
        acts    <- p.activities(me, Some(acct.id), d(1, 1), d(12, 31))
      } yield assertTrue(acts.size == 3, reports.collect { case Right(r) => r.imported }.sum == 3)
    },
    test("refused: another owner's account, in a write, a read and a toggle") {
      val (me, you) = (newUser, newUser)
      for {
        p      <- pf
        mine   <- account(me, Title("Private"))
        theirs <- p.accounts(you)
        write  <- p.addActivity(you, activity(mine, ActivityType.Deposit, d(7, 1), amount = Some("1"))).flip
        read   <- p.holdings(you, Some(List(mine.id)), d(7, 1), usd).flip
        gone   <- p.setAccountActive(you, mine.id, active = false)
      } yield assertTrue(
        theirs.isEmpty,
        write == PortfolioError.AccountNotFound(mine.id),
        read == PortfolioError.AccountNotFound(mine.id),
        gone.isEmpty
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
