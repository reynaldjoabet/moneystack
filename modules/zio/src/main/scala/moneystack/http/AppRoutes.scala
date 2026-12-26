package moneystack.http

import moneystack.db.{AuditLog, Holdings, Portfolios, Recommendations, Subscriptions, Users}
import moneystack.domain.*
import moneystack.external.MarketData
import moneystack.http.AppJson.{*, given}
import moneystack.http.AuthJson.userEncoder
import moneystack.platform.{Auth, HttpSupport, JsonHelper}
import moneystack.platform.HttpSupport.{authed, bad}
import moneystack.service.{PortfolioService, RecommendationService, SubscriptionService}

import io.circe.Encoder
import io.circe.generic.semiauto.deriveEncoder
import io.github.iltotore.iron.circe.given
import zio.*
import zio.http.*

import java.util.UUID

/**
 * Investor portfolios, analysts' models and recommendations, plans and subscriptions, market quotes, and the admin
 * and accountant routes of the root app: the same paths, bodies and statuses as the cats app's `Routes`. Portfolios
 * are visible to their owner only.
 */
final class AppRoutes(
    principal: Principal,
    users: Users,
    audit: AuditLog,
    portfolios: Portfolios,
    holdings: Holdings,
    recommendations: Recommendations,
    subscriptions: Subscriptions,
    market: MarketData,
    portfolioSvc: PortfolioService,
    recommendationSvc: RecommendationService,
    subscriptionSvc: SubscriptionService
) {

  private given Encoder[AuditLog.Event] = deriveEncoder

  private val investor: Auth   = principal.withRole(Role.Investor)
  private val analyst: Auth    = principal.withRole(Role.Analyst)
  private val admin: Auth      = principal.withRole(Role.Admin)
  private val accountant: Auth = principal.withRole(Role.Accountant)

  private def origin(req: Request): AuditLog.Origin =
    AuditLog.Origin(moneystack.http.Middleware.requestId(req), req.rawHeader("X-Forwarded-For"))

  /** The caller's own portfolio; someone else's answers 404, as if it did not exist. */
  private def ownPortfolio(owner: UserId, id: UUID): IO[Response, Portfolio] =
    portfolios.find(PortfolioId.assume(id)).flatMap {
      case Some(p) if p.userId == owner => ZIO.succeed(p)
      case _                            => ZIO.fail(JsonHelper.error(Status.NotFound, "portfolio not found"))
    }

  /** A domain error as 400 with its name, as the cats app answers model and subscription errors. */
  private def refused(err: Any): Response = bad(err.toString)

  private val investorRoutes = Routes(
    Method.POST / "investor" / "portfolios" -> handler((req: Request) =>
      authed(investor, req)(u =>
        for {
          b   <- JsonHelper.body[CreatePortfolioBody](req)
          now <- Clock.instant
          p   <- portfolios.createPortfolio(Portfolio(PortfolioId.assume(UUID.randomUUID()), u, b.name, b.baseCurrency, b.backedBy, now))
        } yield JsonHelper.created(p)
      )
    ),
    Method.GET / "investor" / "portfolios" -> handler((req: Request) =>
      authed(investor, req)(u => portfolios.listFor(u).map(JsonHelper.ok(_)))
    ),
    Method.POST / "investor" / "portfolios" / uuid("id") / "holdings" -> handler((id: UUID, req: Request) =>
      authed(investor, req)(u =>
        for {
          p   <- ownPortfolio(u, id)
          b   <- JsonHelper.body[UpsertHoldingBody](req)
          now <- Clock.instant
          h   <- holdings.upsert(Holding(HoldingId.assume(UUID.randomUUID()), p.id, b.ticker, b.exchange, b.quantity, b.avgCostUnit, now))
        } yield JsonHelper.created(h)
      )
    ),
    Method.GET / "investor" / "portfolios" / uuid("id") / "valuation" -> handler((id: UUID, req: Request) =>
      authed(investor, req)(u => ownPortfolio(u, id).flatMap(portfolioSvc.value).map(JsonHelper.ok(_)))
    ),
    Method.GET / "investor" / "portfolios" / uuid("id") / "performance" -> handler((id: UUID, req: Request) =>
      authed(investor, req)(u =>
        for {
          p     <- ownPortfolio(u, id)
          today <- HttpSupport.today
          perf  <- portfolioSvc.performance(p, today)
        } yield JsonHelper.ok(perf)
      )
    ),
    Method.POST / "investor" / "subscribe" -> handler((req: Request) =>
      authed(investor, req)(u =>
        JsonHelper.body[SubscribeBody](req).flatMap(b => subscriptionSvc.subscribe(u, b.planId).mapBoth(refused, JsonHelper.created(_)))
      )
    )
  )

  private val analystRoutes = Routes(
    Method.POST / "analyst" / "models" -> handler((req: Request) =>
      authed(analyst, req)(u =>
        for {
          b   <- JsonHelper.body[CreateModelBody](req)
          now <- Clock.instant
          mp = ModelPortfolio(ModelPortfolioId.assume(UUID.randomUUID()), b.name, b.strategy, u, now, now, b.description)
          saved <- portfolioSvc.saveModel(mp, b.allocations).mapError(refused)
        } yield JsonHelper.created(saved)
      )
    ),
    Method.POST / "analyst" / "recommendations" -> handler((req: Request) =>
      authed(analyst, req)(u =>
        JsonHelper.body[PublishRecBody](req).flatMap(b =>
          recommendationSvc.publish(u, b.modelId, b.ticker, b.exchange, b.action, b.rationale, b.targetWeightBps).map(JsonHelper.created(_))
        )
      )
    )
  )

  /** Open to anyone, as in the cats app. */
  private val publicRoutes = Routes(
    Method.GET / "plans"                               -> handler(subscriptions.listPlans.map(JsonHelper.ok(_))),
    Method.GET / "models"                              -> handler(portfolios.listModels(AppRoutes.MaxModels).map(JsonHelper.ok(_))),
    Method.GET / "models" / uuid("id") / "allocations" -> handler((id: UUID, _: Request) =>
      portfolios.modelAllocations(ModelPortfolioId.assume(id)).map(JsonHelper.ok(_))
    ),
    Method.GET / "recommendations" -> handler((req: Request) =>
      HttpSupport.withDefault(
        req,
        "limit",
        20
      )(HttpSupport.int).flatMap(n => recommendations.listLatest(n.max(1).min(500))).map(JsonHelper.ok(_))
    ),
    Method.GET / "quote" / string("ticker") / string("exchange") -> handler((t: String, e: String, _: Request) =>
      (for {
        ticker   <- ZIO.fromEither(Ticker.either(t)).mapError(bad)
        exchange <- ZIO.fromEither(Exchange.either(e)).mapError(bad)
        quote    <- market.quote(ticker, exchange)
      } yield quote.fold(Response.status(Status.NotFound))(JsonHelper.ok(_))).merge
    )
  )

  private val adminRoutes = Routes(
    Method.POST / "admin" / "plans" -> handler((req: Request) =>
      authed(admin, req)(_ =>
        JsonHelper.body[UpsertPlanBody](req).flatMap(b =>
          subscriptions.upsertPlan(Plan(PlanId.assume(UUID.randomUUID()), b.code, b.name, b.priceMinor, b.currency, b.interval, b.active))
            .map(JsonHelper.created(_))
        )
      )
    ),
    // The first admin is promoted in SQL, see the README.
    Method.PUT / "admin" / "users" / uuid("id") / "role" -> handler((id: UUID, req: Request) =>
      authed(admin, req)(adminId =>
        JsonHelper.body[SetRoleBody](req).flatMap(b =>
          users.setRole(UserId.assume(id), b.role).flatMap {
            case None    => ZIO.succeed(JsonHelper.error(Status.NotFound, "user not found"))
            case Some(u) =>
              audit.record(AuditLog.RoleChanged, origin(req), Some(adminId), Some(u.id), Some(s"role=${Role.render(b.role)}"))
                .as(JsonHelper.ok(u)(using userEncoder))
          }
        )
      )
    ),
    // Newest first; `user` narrows it to events about one account.
    Method.GET / "admin" / "audit" -> handler((req: Request) =>
      authed(admin, req)(_ =>
        for {
          subject <- HttpSupport.optional(req, "user")(s => HttpSupport.uuid("user", UserId.assume)(s).left.map(_ => "user must be a UUID"))
          n       <- HttpSupport.limit(req)
          events  <- audit.recent(subject, n)
        } yield JsonHelper.ok(events)
      )
    )
  )

  private val accountantRoutes = Routes(
    Method.GET / "accountant" / "users" / string("user") / "payments" -> handler((user: String, req: Request) =>
      authed(accountant, req)(_ =>
        scala.util.Try(UUID.fromString(user)).toOption match {
          case None     => ZIO.succeed(Response.status(Status.BadRequest))
          case Some(id) => subscriptions.listPaymentsFor(UserId.assume(id), AppRoutes.MaxPayments).map(JsonHelper.ok(_))
        }
      )
    )
  )

  val routes: Routes[Any, Response] = investorRoutes ++ analystRoutes ++ publicRoutes ++ adminRoutes ++ accountantRoutes
}

object AppRoutes {

  /** The most models `GET /models` lists, newest first. */
  inline val MaxModels = 500

  /** The most payments the accountant's list shows, as in the cats app. */
  inline val MaxPayments = 200

  val layer: URLayer[
    Principal & Users & AuditLog & Portfolios & Holdings & Recommendations & Subscriptions & MarketData & PortfolioService &
      RecommendationService & SubscriptionService,
    AppRoutes
  ] = ZLayer.derive[AppRoutes]
}
