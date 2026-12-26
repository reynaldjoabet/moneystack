package moneystack.it

import moneystack.App
import moneystack.auth.{Passwords, Tokens}
import moneystack.accounting.AccountingModule
import moneystack.budget.BudgetModule
import moneystack.config.*
import moneystack.db.{AuditLog, PasswordResets, Users}
import moneystack.domain.CurrencyCode
import moneystack.external.{SandboxMailer, SandboxNotifications}
import moneystack.http.{AuthRoutes, HealthRoutes, Principal}
import moneystack.platform.JsonHelper
import moneystack.portfolio.PortfolioModule
import moneystack.service.PasswordResetService

import com.augustnagro.magnum.magzio.TransactorZIO
import io.circe.Json
import zio.*
import zio.http.*

/** The whole app over a test database, answering requests without a socket. */
object TestApp {

  val config: AppConfig = AppConfig(
    DbConfig("unused", 5432, "unused", None, "unused", 4, migrateOnStart = false, DbSsl.Disabled, 30.seconds, 60.seconds),
    HttpConfig("127.0.0.1", 0, 30.seconds, 60.seconds, 20.seconds, 1024 * 1024, Nil, 0.seconds),
    AuthConfig(Config.Secret("t" * Tokens.MinSecretBytes), "moneystack", 1.hour, 30.minutes, 1.minute),
    LedgerConfig(CurrencyCode.USD)
  )

  type Env = TransactorZIO & SandboxMailer & SandboxNotifications & HealthRoutes.Draining & AccountingModule & PortfolioModule &
    BudgetModule &
    Routes[Any, Response]

  /** A fresh database and app per test. */
  val layer: TaskLayer[Env] =
    ZLayer.make[Env](
      ZLayer.succeed(config),
      ZLayer.succeed(config.auth),
      TestDatabase.transactor,
      Users.layer,
      PasswordResets.layer,
      AuditLog.layer,
      Passwords.layer,
      ZLayer.succeed(Tokens(config.auth.jwtSecret, config.auth.issuer, config.auth.tokenTtl)),
      SandboxMailer.layer,
      PasswordResetService.layer,
      Principal.layer,
      AuthRoutes.layer,
      HealthRoutes.draining,
      HealthRoutes.layer,
      App.modules,
      App.rootParts,
      ZLayer(App.routes)
    )

  final case class Answer(status: Status, headers: Headers, json: Json) {
    def str(path: String*): String = path.foldLeft(json.hcursor: io.circe.ACursor)(_.downField(_)).as[String].toOption.getOrElse("")
  }

  def send(req: Request): RIO[Routes[Any, Response], Answer] =
    ZIO.serviceWithZIO[Routes[Any, Response]](routes =>
      ZIO.scoped(routes.runZIO(req)).flatMap(resp =>
        resp.body.asString.map(text => Answer(resp.status, resp.headers, JsonHelper.parse(text).getOrElse(Json.fromString(text))))
      )
    )

  def sendJson(method: Method, path: String, body: Json, token: Option[String] = None): RIO[Routes[Any, Response], Answer] =
    send(withToken(Request(method = method, url = URL.decode(path).toOption.get, body = Body.fromString(JsonHelper.print(body))), token))

  def get(path: String, token: Option[String] = None): RIO[Routes[Any, Response], Answer] =
    // URL.decode, not Request.get(path): that one would take a query string as part of the path
    send(withToken(Request.get(URL.decode(path).toOption.get), token))

  private def withToken(req: Request, token: Option[String]): Request =
    token.fold(req)(t => req.addHeader(Header.Authorization.Bearer(t)))
}
