package moneystack

import moneystack.auth.{Passwords, Tokens}
import moneystack.accounting.AccountingModule
import moneystack.budget.BudgetModule
import moneystack.config.{AppConfig, DbConfig}
import moneystack.db.{AuditLog, PasswordResets, Users}
import moneystack.external.SandboxMailer
import moneystack.http.{AuthRoutes, HealthRoutes, Principal}
import moneystack.platform.{LogContext, Migrations}
import moneystack.portfolio.PortfolioModule
import moneystack.service.PasswordResetService

import com.augustnagro.magnum.magzio.TransactorZIO
import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import zio.*
import zio.http.Server
import zio.logging.backend.SLF4J

import javax.sql.DataSource

/**
 * The ZIO app: the same database and API as the cats app, on ZIO, zio-http and Magnum. Run one of the two apps
 * against a database, not both: they share tables, and the ledger's numbering assumes one writer per database.
 */
object Main extends ZIOAppDefault {

  /** The app's own migrations, then each module's: the order they are applied in. */
  val migrations: List[String] = List("app", AccountingModule.migrations, PortfolioModule.migrations, BudgetModule.migrations)

  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = Runtime.removeDefaultLoggers >>> SLF4J.slf4j

  /**
   * The whole shutdown, after which the process ends anyway: the drain delay (5 s by default), 20 s for requests in
   * flight, and 3 s for the rest, so it stays below Kubernetes' 30 s. ZIO would wait forever by default.
   */
  override def gracefulShutdownTimeout: Duration = 28.seconds

  /** A HikariCP pool whose connections carry the statement and idle-in-transaction timeouts. */
  private val dataSource: ZLayer[AppConfig, Throwable, DataSource] = ZLayer.scoped {
    ZIO.serviceWith[AppConfig](_.db).flatMap { (db: DbConfig) =>
      ZIO.fromAutoCloseable(ZIO.attemptBlocking {
        val hc = new HikariConfig()
        hc.setJdbcUrl(db.jdbcUrl)
        hc.setUsername(db.user)
        db.password.foreach(p => hc.setPassword(p.stringValue))
        hc.setMaximumPoolSize(db.poolMax)
        hc.setPoolName("moneystack")
        hc.addDataSourceProperty(
          "options",
          s"-c statement_timeout=${db.statementTimeout.toMillis} -c idle_in_transaction_session_timeout=${db.idleInTransactionTimeout.toMillis}"
        )
        new HikariDataSource(hc)
      })
    }
  }

  private val serverConfig: URLayer[AppConfig, Server.Config] = ZLayer.fromFunction { (cfg: AppConfig) =>
    Server.Config.default
      .binding(cfg.http.host, cfg.http.port)
      .idleTimeout(cfg.http.idleTimeout)
      .gracefulShutdownTimeout(cfg.http.shutdownTimeout)
      // Bodies are read whole, and one over the limit is refused with 413 before a route sees it.
      .disableRequestStreaming(cfg.http.maxBodyBytes)
  }

  private val migrate: RIO[AppConfig, Unit] =
    ZIO.serviceWithZIO[AppConfig] { cfg =>
      if (cfg.db.migrateOnStart)
        ZIO.attemptBlocking(Migrations.run(cfg.db.migrationTarget, migrations)).flatMap(n =>
          ZIO.logInfo("Migrations applied") @@ LogContext.kv("count" -> n)
        )
      else ZIO.logWarning("Migrations skipped: DB_MIGRATE_ON_START=false")
    }

  private val serve =
    for {
      cfg      <- ZIO.service[AppConfig]
      draining <- ZIO.service[HealthRoutes.Draining]
      routes   <- App.routes
      // Allowed on purpose for now, so said at every start: there are no real providers yet.
      _    <- ZIO.logWarning("Password reset emails are kept in memory, not sent: no mail provider is configured")
      _    <- ZIO.logWarning("Payments, CRM, market data and notifications are sandboxes: nothing is charged or sent")
      port <- Server.install(routes)
      _    <- ZIO.logInfo("Listening") @@ LogContext.kv("host" -> cfg.http.host, "port" -> port)
      // On interrupt (SIGTERM), before the server is released: report not-ready, then give load balancers
      // `drainDelay` to notice before the server stops accepting connections and drains requests in flight.
      _ <- ZIO.never.onInterrupt(
        draining.flag.set(true) *>
          (ZIO.logInfo("Shutting down: draining") @@ LogContext.kv("drainDelay" -> cfg.http.drainDelay)) *>
          ZIO.sleep(cfg.http.drainDelay)
      )
    } yield ()

  val run: ZIO[Any, Any, Unit] = (migrate *> serve).provide(
    AppConfig.layer,
    dataSource,
    TransactorZIO.layer,
    Users.layer,
    PasswordResets.layer,
    AuditLog.layer,
    Passwords.layer,
    ZLayer.fromFunction((cfg: AppConfig) => Tokens(cfg.auth.jwtSecret, cfg.auth.issuer, cfg.auth.tokenTtl)),
    ZLayer.fromFunction((cfg: AppConfig) => cfg.auth),
    SandboxMailer.layer,
    PasswordResetService.layer,
    Principal.layer,
    AuthRoutes.layer,
    HealthRoutes.draining,
    HealthRoutes.layer,
    App.modules,
    App.rootParts,
    serverConfig,
    Server.live
  )
}
