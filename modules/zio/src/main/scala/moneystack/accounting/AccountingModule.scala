package moneystack.accounting

import moneystack.domain.CurrencyCode
import moneystack.accounting.http.AccountingRoutes
import moneystack.accounting.service.*
import moneystack.platform.Auth

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.http.{Response, Routes}

/** The accounting module's services, wired over one transactor. */
final class AccountingModule(
    val ledger: LedgerService,
    val catalog: CatalogService,
    val trade: TradeService,
    val banking: BankingService,
    val workflow: WorkflowService,
    val cash: CashService
) {

  /** Creates the system chart of accounts. Run once at startup. */
  def bootstrap: UIO[Unit] = ledger.bootstrap

  /** All accountant routes; `auth` answers the caller's user id when they may use them. */
  def routes(auth: Auth): Routes[Any, Response] = AccountingRoutes(auth, ledger, catalog, trade, banking, workflow, cash)
}

object AccountingModule {

  /** Flyway migrations under `db/migration/accounting`. */
  val migrations: String = "accounting"

  /** The module over `xa`, with amounts valued in `baseCurrency`; the system accounts exist once it is built. */
  def layer(baseCurrency: CurrencyCode): URLayer[TransactorZIO, AccountingModule] =
    ZLayer.fromZIO {
      ZIO.serviceWith[TransactorZIO] { xa =>
        val posting = Posting(baseCurrency)
        val trade   = TradeService(xa, posting)
        AccountingModule(
          LedgerService(xa, posting),
          CatalogService(xa, posting),
          trade,
          BankingService(xa, posting),
          WorkflowService(xa, trade),
          CashService(xa, posting)
        )
      }.tap(_.bootstrap)
    }
}
