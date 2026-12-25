package moneystack.budget

import moneystack.domain.CurrencyCode
import moneystack.budget.db.*
import moneystack.budget.http.BudgetRoutes
import moneystack.budget.service.*
import moneystack.platform.Auth

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.http.{Response, Routes}

/** The budget module's services, wired over one transactor. */
final class BudgetModule(val money: MoneyService, val plans: PlanService, val insights: InsightService) {

  /** Routes under `/budget`, acting as the user `auth` returns. */
  def routes(auth: Auth, defaultCurrency: CurrencyCode): Routes[Any, Response] =
    BudgetRoutes(auth, defaultCurrency, money, plans, insights).routes
}

object BudgetModule {

  /** Flyway migrations under `db/migration/budget`. */
  val migrations: String = "budget"

  val layer: URLayer[TransactorZIO, BudgetModule] =
    ZLayer.makeSome[TransactorZIO, BudgetModule](
      Wallets.layer,
      Catalog.layer,
      Transactions.layer,
      Plans.layer,
      Imports.layer,
      Loader.layer,
      MoneyService.layer,
      PlanService.layer,
      InsightService.layer,
      ZLayer.derive[BudgetModule]
    )
}
