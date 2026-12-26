package moneystack.portfolio.http

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.domain.Quote // not the root app's moneystack.domain.Quote
import moneystack.portfolio.service.*
import moneystack.platform.{Auth, HttpSupport, JsonHelper, RouteSupport}
import moneystack.platform.HttpSupport.{authed, Handled}

import io.circe.Encoder
import zio.*
import zio.http.*

import java.time.LocalDate
import java.util.UUID
import scala.util.Try

/**
 * The caller's own portfolio under `/portfolio`: every read and write is scoped to the authenticated user. Assets,
 * quotes and FX rates form a shared catalogue. The same paths, parameters, bodies and statuses as the cats app's
 * `PortfolioRoutes`.
 */
final class PortfolioRoutes(
    auth: Auth,
    defaultCurrency: CurrencyCode,
    portfolio: PortfolioService,
    planning: PlanningService,
    netWorth: NetWorthService
) {

  import PortfolioJson.given

  private val support = RouteSupport[PortfolioError](auth, PortfolioRoutes.failed)
  import support.*

  // ---- parameters ----

  private def currency(req: Request): IO[Response, CurrencyCode] =
    HttpSupport.withDefault(req, "currency", defaultCurrency)(s => CurrencyCode.either(s.toUpperCase))

  /** Kinds of other assets to leave out of the net worth: `?exclude=vehicle&exclude=real_estate`. */
  private def without(req: Request): IO[Response, Set[AltAssetKind]] = HttpSupport.all(req, "exclude")(AltAssetKind.parse).map(_.toSet)

  /** Repeated `account` parameters; none means every account. */
  private def accountFilter(req: Request): IO[Response, Option[List[InvestmentAccountId]]] =
    HttpSupport.all(req, "account")(HttpSupport.uuid("account id", InvestmentAccountId.assume)).map(ids => Option.when(ids.nonEmpty)(ids))

  private def decimal(s: String): Either[String, BigDecimal] = Try(BigDecimal(s)).toOption.toRight(s"not a number: $s")

  /** A taxonomy in the path. The cats app's route doesn't match one that isn't valid, so this is a 404 too. */
  private def taxonomy(s: String): IO[Response, Taxonomy] =
    ZIO.fromEither(Taxonomy.either(s)).orElseFail(Response.status(Status.NotFound))

  /** A read over the account filter, a period and a currency. */
  private def ranged[A: Encoder](req: Request)(
      read: (UserId, Option[List[InvestmentAccountId]], LocalDate, LocalDate, CurrencyCode) => IO[PortfolioError, A]
  ): Handled =
    authed(auth, req)(u =>
      for {
        ids    <- accountFilter(req)
        (f, t) <- HttpSupport.period(req)
        ccy    <- currency(req)
        out    <- read(u, ids, f, t, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
      } yield out
    )

  // ---- routes ----

  private val accounts = Routes(
    Method.GET / "portfolio" / "accounts" -> handler((req: Request) => authed(auth, req)(u => portfolio.accounts(u).map(JsonHelper.ok(_)))),
    Method.POST / "portfolio" / "accounts" -> handler((req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[PortfolioService.NewAccount](req).flatMap(b => portfolio.createAccount(u, b)).map(JsonHelper.created(_))
      )
    ),
    Method.POST / "portfolio" / "accounts" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[PortfolioJson.ActiveBody](req).flatMap(b =>
          portfolio.setAccountActive(u, InvestmentAccountId.assume(id), b.active).map(orNotFound)
        )
      )
    ),
    Method.PUT / "portfolio" / "accounts" / uuid("id") / "balances" -> handler((id: UUID, req: Request) =>
      withBody[PortfolioJson.BalanceBody, BalanceSnapshot](req)((u, b) =>
        portfolio.recordBalance(u, BalanceSnapshot(InvestmentAccountId.assume(id), b.date, b.balance, b.invested.getOrElse(BigDecimal(0))))
      )
    ),
    Method.POST / "portfolio" / "accounts" / uuid("id") / "import" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        for {
          dry <- HttpSupport.withDefault(req, "dryRun", false)(HttpSupport.boolean)
          csv <- text(req)
          out <- portfolio.importCsv(u, InvestmentAccountId.assume(id), csv, dry).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  private val catalogue = Routes(
    Method.GET / "portfolio" / "assets"  -> handler((req: Request) => authed(auth, req)(_ => portfolio.assets.map(JsonHelper.ok(_)))),
    Method.POST / "portfolio" / "assets" -> handler((req: Request) =>
      withBody[PortfolioService.NewAsset, Asset](req, Status.Created)((_, b) => portfolio.createAsset(b))
    ),
    Method.PUT / "portfolio" / "assets" / uuid("id") / "classifications" / string("taxonomy") ->
      handler((id: UUID, t: String, req: Request) =>
        taxonomy(t).flatMap(tax =>
          withBody[List[PortfolioJson.CategoryWeight], List[Classification]](req)((_, cs) =>
            portfolio.classify(AssetId.assume(id), tax, cs.map(c => c.category -> c.weightBps))
          )
        )
      ),
    Method.GET / "portfolio" / "watchlist" ->
      handler((req: Request) => authed(auth, req)(u => HttpSupport.today.flatMap(portfolio.watchlist(u, _)).map(JsonHelper.ok(_)))),
    Method.PUT / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => portfolio.watch(u, AssetId.assume(id)))
    ),
    Method.DELETE / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => portfolio.unwatch(u, AssetId.assume(id)))
    ),
    Method.PUT / "portfolio" / "quotes" -> handler((req: Request) =>
      withBody[List[Quote], Map[String, Int]](req)((_, qs) => portfolio.addQuotes(qs).map(n => Map("saved" -> n)))
    ),
    Method.PUT / "portfolio" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxRate], Map[String, Int]](req)((_, rs) => portfolio.addFxRates(rs).map(n => Map("saved" -> n)))
    )
  )

  private val activities = Routes(
    Method.GET / "portfolio" / "activities" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          ids    <- accountFilter(req)
          (f, t) <- HttpSupport.period(req)
          as     <- portfolio.activities(u, ids.flatMap(_.headOption), f, t)
        } yield JsonHelper.ok(as)
      )
    ),
    Method.POST / "portfolio" / "activities" -> handler((req: Request) =>
      withBody[PortfolioService.NewActivity, Activity](req, Status.Created)((u, b) => portfolio.addActivity(u, b))
    ),
    Method.PUT / "portfolio" / "activities" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[PortfolioService.NewActivity, Activity](req)((u, b) => portfolio.updateActivity(u, ActivityId.assume(id), b))
    ),
    Method.DELETE / "portfolio" / "activities" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => portfolio.deleteActivity(u, ActivityId.assume(id)))
    )
  )

  private val readModels = Routes(
    Method.GET / "portfolio" / "holdings" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          ids <- accountFilter(req)
          day <- HttpSupport.asOf(req)
          ccy <- currency(req)
          out <- portfolio.holdings(u, ids, day, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    ),
    Method.GET / "portfolio" / "history"     -> handler((req: Request) => ranged(req)(portfolio.history)),
    Method.GET / "portfolio" / "performance" -> handler((req: Request) => ranged(req)(portfolio.performance)),
    Method.GET / "portfolio" / "income"      -> handler((req: Request) => ranged(req)(portfolio.income)),
    Method.GET / "portfolio" / "realized"    -> handler((req: Request) => ranged(req)(portfolio.realized)),
    Method.GET / "portfolio" / "allocation"  -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          t   <- HttpSupport.withDefault(req, "taxonomy", Analytics.AssetKindTaxonomy)(HttpSupport.text)
          day <- HttpSupport.asOf(req)
          ccy <- currency(req)
          out <- portfolio.allocation(u, t, day, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  private val targets = Routes(
    Method.PUT / "portfolio" / "targets" / string("taxonomy") -> handler((t: String, req: Request) =>
      taxonomy(t).flatMap(tax =>
        withBody[List[PortfolioJson.CategoryWeight], List[AllocationTarget]](req)((u, cs) =>
          portfolio.setTargets(u, tax, cs.map(c => c.category -> c.weightBps))
        )
      )
    ),
    Method.GET / "portfolio" / "targets" / string("taxonomy") / "drift" -> handler((t: String, req: Request) =>
      authed(auth, req)(u =>
        for {
          tax <- taxonomy(t)
          day <- HttpSupport.asOf(req)
          ccy <- currency(req)
          out <- portfolio.drift(u, tax, day, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    ),
    Method.GET / "portfolio" / "targets" / string("taxonomy") / "rebalance" -> handler((t: String, req: Request) =>
      authed(auth, req)(u =>
        for {
          tax  <- taxonomy(t)
          cash <- HttpSupport.withDefault(req, "cash", BigDecimal(0))(decimal)
          mode <- HttpSupport.withDefault(req, "mode", RebalanceMode.BuyOnly)(RebalanceMode.parse)
          day  <- HttpSupport.asOf(req)
          ccy  <- currency(req)
          out  <- portfolio.rebalance(u, tax, cash, mode, day, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  private val limits = Routes(
    Method.GET / "portfolio" / "limits" -> handler((req: Request) =>
      authed(auth, req)(u => currency(req).flatMap(ccy => portfolio.limits(u, ccy).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))))
    ),
    Method.POST / "portfolio" / "limits" -> handler((req: Request) =>
      withBody[PortfolioService.NewLimit, ContributionLimit](req, Status.Created)((u, b) => portfolio.createLimit(u, b))
    ),
    Method.DELETE / "portfolio" / "limits" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => portfolio.deleteLimit(u, LimitId.assume(id)))
    )
  )

  private val planningRoutes = Routes(
    Method.GET / "portfolio" / "goals" -> handler((req: Request) =>
      authed(auth, req)(u => HttpSupport.asOf(req).flatMap(day => planning.goals(u, day).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))))
    ),
    Method.POST / "portfolio" / "goals" -> handler((req: Request) =>
      withBody[PlanningService.NewGoal, Goal](req, Status.Created)((u, b) => planning.createGoal(u, b))
    ),
    Method.DELETE / "portfolio" / "goals" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => planning.deleteGoal(u, GoalId.assume(id)))
    ),
    Method.POST / "portfolio" / "planning" / "save-up" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        (JsonHelper.body[SaveUpInput](req) <*> HttpSupport.asOf(req)).map((in, day) => answer(planning.saveUp(in, day)))
      )
    ),
    Method.POST / "portfolio" / "planning" / "fire" -> handler((req: Request) =>
      authed(auth, req)(_ => JsonHelper.body[PortfolioJson.FireBody](req).map(b => answer(planning.fire(b.input))))
    )
  )

  private val netWorthRoutes = Routes(
    Method.GET / "portfolio" / "alt-assets" ->
      handler((req: Request) => authed(auth, req)(u => netWorth.altAssets(u).map(JsonHelper.ok(_)))),
    Method.POST / "portfolio" / "alt-assets" -> handler((req: Request) =>
      withBody[NetWorthService.NewAltAsset, AltAsset](req, Status.Created)((u, b) => netWorth.createAltAsset(u, b))
    ),
    Method.POST / "portfolio" / "alt-assets" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[PortfolioJson.ActiveBody](req).flatMap(b =>
          netWorth.setAltAssetActive(u, AltAssetId.assume(id), b.active).map(orNotFound)
        )
      )
    ),
    Method.PUT / "portfolio" / "alt-assets" / uuid("id") / "valuations" -> handler((id: UUID, req: Request) =>
      withBody[PortfolioJson.ValuationBody, AltValuation](req)((u, b) =>
        netWorth.addValuation(u, AltValuation(AltAssetId.assume(id), b.date, b.value, b.source.getOrElse(Title("manual"))))
      )
    ),
    Method.GET / "portfolio" / "liabilities" ->
      handler((req: Request) => authed(auth, req)(u => netWorth.liabilities(u).map(JsonHelper.ok(_)))),
    Method.POST / "portfolio" / "liabilities" -> handler((req: Request) =>
      withBody[NetWorthService.NewLiability, Liability](req, Status.Created)((u, b) => netWorth.createLiability(u, b))
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[PortfolioJson.ActiveBody](req).flatMap(b =>
          netWorth.setLiabilityActive(u, LiabilityId.assume(id), b.active).map(orNotFound)
        )
      )
    ),
    Method.PUT / "portfolio" / "liabilities" / uuid("id") / "statements" -> handler((id: UUID, req: Request) =>
      withBody[PortfolioJson.StatementBody, LiabilityStatement](req)((u, b) =>
        netWorth.addStatement(u, LiabilityStatement(LiabilityId.assume(id), b.date, b.balance))
      )
    ),
    Method.GET / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler((id: UUID, req: Request) =>
      run(req)(u => netWorth.payments(u, LiabilityId.assume(id)))
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler((id: UUID, req: Request) =>
      withBody[NetWorthService.NewLoanPayment, LoanPayment](req, Status.Created)((u, b) =>
        netWorth.addPayment(u, LiabilityId.assume(id), b)
      )
    ),
    Method.DELETE / "portfolio" / "liabilities" / uuid("id") / "payments" / uuid("payment") ->
      handler((id: UUID, payment: UUID, req: Request) =>
        noContent(req)(u => netWorth.deletePayment(u, LiabilityId.assume(id), LoanPaymentId.assume(payment)))
      ),
    Method.GET / "portfolio" / "liabilities" / uuid("id") / "schedule" -> handler((id: UUID, req: Request) =>
      run(req)(u => netWorth.schedule(u, LiabilityId.assume(id)))
    ),
    Method.GET / "portfolio" / "net-worth" -> handler((req: Request) =>
      authed(auth, req)(u =>
        (HttpSupport.asOf(req) <*> currency(req) <*> without(req)).flatMap((day, ccy, kinds) =>
          netWorth.netWorth(u, day, ccy, kinds).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        )
      )
    ),
    Method.GET / "portfolio" / "net-worth" / "history" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          (f, t) <- HttpSupport.period(req)
          ccy    <- currency(req)
          kinds  <- without(req)
          out    <- netWorth.history(u, f, t, ccy, kinds).mapBoth(PortfolioRoutes.failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  val routes: Routes[Any, Response] =
    accounts ++ catalogue ++ activities ++ readModels ++ targets ++ limits ++ planningRoutes ++ netWorthRoutes
}

object PortfolioRoutes {

  /**
   * The status each error answers with. No `case _`: a new error doesn't compile until it has one. The body is the
   * error's own description, as in the cats app; none of them hold anything internal.
   */
  def failed(err: PortfolioError): Response = {
    import PortfolioError.*
    val body = Map("error" -> err.toString)
    err match {
      case AccountNotFound(_) | AssetNotFound(_) | ActivityNotFound(_) | GoalNotFound(_) | LimitNotFound(_) | AltAssetNotFound(_) |
          LiabilityNotFound(_) | LoanPaymentNotFound(_) => JsonHelper.respond(Status.NotFound, body)
      case DuplicateSymbol(_) | InsufficientQuantity(_, _, _, _) => JsonHelper.respond(Status.Conflict, body)
      case ImportFailed(errors)                                  => JsonHelper.respond(Status.BadRequest, Map("errors" -> errors))
      case InvalidActivity(_) | CurrencyMismatch(_, _) | MissingFxRate(_, _) | WrongTracking(_, _) | InvalidPeriod(_, _) |
          InvalidTargets(_) | InvalidInput(_) => JsonHelper.respond(Status.BadRequest, body)
    }
  }
}
