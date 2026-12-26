package moneystack.portfolio

import moneystack.domain.CurrencyCode
import moneystack.portfolio.db.*
import moneystack.portfolio.http.PortfolioRoutes
import moneystack.portfolio.service.*
import moneystack.platform.Auth

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.http.{Response, Routes}

/** The portfolio module's services, wired over one transactor. */
final class PortfolioModule(val portfolio: PortfolioService, val planning: PlanningService, val netWorth: NetWorthService) {

  /** Routes under `/portfolio`, acting as the user `auth` returns. */
  def routes(auth: Auth, defaultCurrency: CurrencyCode): Routes[Any, Response] =
    PortfolioRoutes(auth, defaultCurrency, portfolio, planning, netWorth).routes
}

object PortfolioModule {

  /** Flyway migrations under `db/migration/portfolio`. */
  val migrations: String = "portfolio"

  val layer: URLayer[TransactorZIO, PortfolioModule] =
    ZLayer.makeSome[TransactorZIO, PortfolioModule](
      Accounts.layer,
      Market.layer,
      Activities.layer,
      Plans.layer,
      BalanceSheet.layer,
      PortfolioService.layer,
      PlanningService.layer,
      NetWorthService.layer,
      ZLayer.derive[PortfolioModule]
    )
}
