package moneystack

import moneystack.accounting.AccountingModule
import moneystack.budget.BudgetModule
import moneystack.config.AppConfig
import moneystack.db.{AuditLog, Holdings, Portfolios, Recommendations, Subscriptions, Users}
import moneystack.domain.Role
import moneystack.external.*
import moneystack.http.{AppRoutes, AuthRoutes, HealthRoutes, Middleware, Principal}
import moneystack.portfolio.PortfolioModule
import moneystack.service.{LedgerAccounting, PortfolioService, RecommendationService, SubscriptionService}

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.http.{Response, Routes}

/** Every route of the app, behind the middleware. */
object App {

  type Modules = AccountingModule & PortfolioModule & BudgetModule

  val routes: URIO[AppConfig & HealthRoutes & AuthRoutes & AppRoutes & Principal & Modules, Routes[Any, Response]] =
    for {
      cfg        <- ZIO.service[AppConfig]
      health     <- ZIO.service[HealthRoutes]
      auth       <- ZIO.service[AuthRoutes]
      app        <- ZIO.service[AppRoutes]
      principal  <- ZIO.service[Principal]
      accounting <- ZIO.service[AccountingModule]
      portfolio  <- ZIO.service[PortfolioModule]
      budget     <- ZIO.service[BudgetModule]
      base = cfg.ledger.baseCurrency
    } yield (health.routes ++ auth.routes ++ app.routes ++
      accounting.routes(principal.withRole(Role.Accountant)) ++
      portfolio.routes(principal.known, base) ++
      budget.routes(principal.known, base)) @@ Middleware(cfg.http)

  /** The feature modules, over one transactor. Building them creates the ledger's system accounts. */
  val modules: URLayer[AppConfig & TransactorZIO, Modules] =
    ZLayer.service[AppConfig].flatMap(cfg => AccountingModule.layer(cfg.get.ledger.baseCurrency)) ++
      PortfolioModule.layer ++ BudgetModule.layer

  /**
   * The root app's investor, analyst, plan and admin parts. The outside systems are sandboxes for now, as in the cats
   * app: market data has no quotes, payments always succeed, and notifications stay in memory.
   */
  val rootParts: URLayer[TransactorZIO & Users & AuditLog & Principal & AccountingModule, AppRoutes & SandboxNotifications] =
    ZLayer.makeSome[TransactorZIO & Users & AuditLog & Principal & AccountingModule, AppRoutes & SandboxNotifications](
      Portfolios.layer,
      Holdings.layer,
      Recommendations.layer,
      Subscriptions.layer,
      SandboxMarketData.layer,
      SandboxPaymentGateway.layer,
      SandboxCrm.layer,
      SandboxNotifications.layer,
      LedgerAccounting.layer,
      PortfolioService.layer,
      RecommendationService.layer,
      SubscriptionService.layer,
      AppRoutes.layer
    )
}
