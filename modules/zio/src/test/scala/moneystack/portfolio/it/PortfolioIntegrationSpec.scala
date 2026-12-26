package moneystack.portfolio.it

import moneystack.domain.{Bps, CurrencyCode, Title, UserId}
import moneystack.it.TestApp
import moneystack.it.TestApp.*
import moneystack.platform.JsonHelper
import moneystack.portfolio.PortfolioModule
import moneystack.portfolio.api.NetWorthApi
import moneystack.portfolio.domain.*
import moneystack.portfolio.service.PortfolioService.{NewAccount, NewActivity, NewAsset}

import zio.*
import zio.http.{Method, Status}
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
        (dry.imported, dry.createdAssets.map(s => s: String)) == (3, List("NVDA")),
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
    },
    test("recorded loan payments lower the balance by their principal; another user can't add or delete them") {
      val (me, you)                         = (newUser, newUser)
      def pay(date: LocalDate, amount: Int) = NetWorthApi.NewLoanPayment(date, BigDecimal(amount), None, None, None)
      for {
        nw   <- ZIO.serviceWith[PortfolioModule](_.netWorth)
        loan <- nw.createLiability(
          me,
          NetWorthApi.NewLiability(
            LiabilityKind.Personal,
            Title("Loan"),
            usd,
            BigDecimal(12_000),
            BigDecimal("0.12"),
            12,
            d(1, 1),
            None,
            None,
            Some(Repayment.FixedPrincipal)
          )
        )
        sched   <- nw.schedule(me, loan.id)
        notMine <- nw.addPayment(you, loan.id, pay(d(2, 1), 1_000)).flip
        tooMuch <- nw.addPayment(me, loan.id, pay(d(2, 1), 13_000)).either
        paid    <- nw.addPayment(me, loan.id, pay(d(2, 1), 1_000))
        worth   <- nw.netWorth(me, d(6, 1), usd)
        kept    <- nw.deletePayment(you, loan.id, paid.id).flip
        list    <- nw.payments(me, loan.id)
        _       <- nw.deletePayment(me, loan.id, paid.id)
        none    <- nw.payments(me, loan.id)
      } yield assertTrue(
        sched.rows.map(_.principal).distinct == List(BigDecimal(1_000)),
        notMine == PortfolioError.LiabilityNotFound(loan.id),
        tooMuch.isLeft,
        (paid.principal, paid.interest) == (BigDecimal(880), BigDecimal(120)),
        worth.liabilities.map(_.value) == List(BigDecimal(11_120)),
        kept == PortfolioError.LoanPaymentNotFound(paid.id),
        list.map(_.id) == List(paid.id),
        none.isEmpty
      )
    },
    test("a watchlist is its owner's, holds an asset once, and shows the latest price") {
      val (me, you) = (newUser, newUser)
      val unknown   = AssetId.assume(UUID.randomUUID())
      for {
        p       <- pf
        a       <- asset(Symbol("WATCHD"), AssetKind.Equity, usd)
        _       <- p.addQuotes(List(Quote(a.id, d(1, 2), BigDecimal(100)), Quote(a.id, d(1, 5), BigDecimal(110))))
        missing <- p.watch(me, unknown).flip
        _       <- ZIO.foreachParDiscard(1 to 4)(_ => p.watch(me, a.id))
        seen    <- p.watchlist(me, d(1, 6))
        theirs  <- p.watchlist(you, d(1, 6))
        refused <- p.unwatch(you, a.id).either
        _       <- p.unwatch(me, a.id)
        gone    <- p.watchlist(me, d(1, 6))
      } yield assertTrue(
        missing == PortfolioError.AssetNotFound(unknown),
        seen.map(w => (w.asset.id, w.price, w.changePct)) == List((a.id, Some(BigDecimal(110)), Some(BigDecimal(10)))),
        theirs.isEmpty,
        refused.isLeft,
        gone.isEmpty
      )
    },
    test("net worth can leave out kinds of assets") {
      val me = newUser
      for {
        nw <- ZIO.serviceWith[PortfolioModule](_.netWorth)
        _  <- nw.createAltAsset(
          me,
          NetWorthApi.NewAltAsset(AltAssetKind.RealEstate, Title("Flat"), usd, BigDecimal(1_000), d(1, 1), None, None, None, None, None)
        )
        all     <- nw.netWorth(me, d(2, 1), usd)
        without <- nw.netWorth(me, d(2, 1), usd, Set(AltAssetKind.RealEstate))
      } yield assertTrue(all.totalAssets == BigDecimal(1_000), without.totalAssets == BigDecimal(0))
    },
    test("routes: watchlist, loan payments and net worth without a kind of asset over HTTP") {
      def json(text: String) = ZIO.fromEither(JsonHelper.parse(text))
      for {
        login <- json("""{"email":"loans@example.com","password":"correct horse battery","displayName":"Ada","locale":"en"}""")
        loan  <- json(
          """{"kind":"personal","name":"Loan","currency":"USD","principal":1200,"annualRate":0.12,"termMonths":12,"startDate":"2026-01-01","repayment":"fixed_principal"}"""
        )
        payment <- json("""{"date":"2026-02-01","amount":112}""")
        tooMuch <- json("""{"date":"2026-02-01","amount":99999}""")
        empty   <- json("{}")
        token   <- sendJson(Method.POST, "/auth/signup", login).map(a => Some(a.str("token")))
        a       <- asset(Symbol("WATCHR"), AssetKind.Equity, usd)
        nobody  <- get("/portfolio/watchlist")
        put     <- sendJson(Method.PUT, s"/portfolio/watchlist/${a.id.value}", empty, token)
        seen    <- get("/portfolio/watchlist", token)
        del     <- sendJson(Method.DELETE, s"/portfolio/watchlist/${a.id.value}", empty, token)
        made    <- sendJson(Method.POST, "/portfolio/liabilities", loan, token)
        payments = s"/portfolio/liabilities/${made.str("id")}/payments"
        paid  <- sendJson(Method.POST, payments, payment, token)
        many  <- sendJson(Method.POST, payments, tooMuch, token)
        list  <- get(payments, token)
        worth <- get("/portfolio/net-worth?exclude=vehicle&exclude=real_estate", token)
        bad   <- get("/portfolio/net-worth?exclude=boat", token)
      } yield assertTrue(
        nobody.status == Status.Unauthorized,
        put.status.isSuccess,
        seen.json.asArray.exists(_.size == 1),
        del.status.isSuccess,
        made.status.isSuccess,
        paid.status.isSuccess,
        many.status.isClientError,
        list.json.asArray.exists(_.size == 1),
        worth.status == Status.Ok,
        bad.status == Status.BadRequest
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
