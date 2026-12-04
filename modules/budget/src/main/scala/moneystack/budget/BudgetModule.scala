package moneystack.budget

import moneystack.domain.*
import moneystack.budget.db.*
import moneystack.budget.http.BudgetRoutes
import moneystack.budget.service.*
import moneystack.platform.{Auth, Db}

import cats.effect.*
import org.http4s.HttpRoutes
import skunk.Session

/** The budget module's services, wired over one session pool. */
final class BudgetModule[F[_]: Async] private (
    defaultCurrency: CurrencyCode,
    val money: MoneyService[F],
    val plans: PlanService[F],
    val insights: InsightService[F]
) {

  /** Routes under `/budget`, acting as the user `auth` returns. */
  def routes(auth: Auth[F]): HttpRoutes[F] =
    new BudgetRoutes[F](auth, defaultCurrency, money, plans, insights).routes
}

object BudgetModule {

  /** Flyway migrations under `db/migration/budget`. */
  val migrations: String = "budget"

  def make[F[_]: Async](pool: Resource[F, Session[F]], defaultCurrency: CurrencyCode): BudgetModule[F] = {
    val wallets      = Wallets.make[F](pool)
    val catalog      = Catalog.make[F](pool)
    val transactions = Transactions.make[F](pool)
    val plans        = Plans.make[F](pool)
    val loader       = new Loader[F](wallets, catalog, transactions)
    new BudgetModule[F](
      defaultCurrency,
      MoneyService.make[F](wallets, catalog, transactions, plans, Imports.make[F](pool, transactions)),
      PlanService.make[F](new Db[F](pool), loader, wallets, catalog, transactions, plans),
      InsightService.make[F](loader)
    )
  }
}
