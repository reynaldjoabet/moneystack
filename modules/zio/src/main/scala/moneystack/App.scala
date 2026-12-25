package moneystack

import moneystack.budget.BudgetModule
import moneystack.config.AppConfig
import moneystack.http.{AuthRoutes, HealthRoutes, Middleware, Principal}

import zio.*
import zio.http.{Response, Routes}

/** Every route of the app, behind the middleware. */
object App {

  val routes: URIO[AppConfig & HealthRoutes & AuthRoutes & Principal & BudgetModule, Routes[Any, Response]] =
    for {
      cfg       <- ZIO.service[AppConfig]
      health    <- ZIO.service[HealthRoutes]
      auth      <- ZIO.service[AuthRoutes]
      principal <- ZIO.service[Principal]
      budget    <- ZIO.service[BudgetModule]
    } yield (health.routes ++ auth.routes ++ budget.routes(principal.known, cfg.ledger.baseCurrency)) @@ Middleware(cfg.http)
}
