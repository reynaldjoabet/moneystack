package moneystack.config

import moneystack.auth.Tokens
import moneystack.domain.CurrencyCode
import moneystack.platform.Migrations

import zio.*

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try

/** How the app reaches Postgres over TLS: not at all, encrypted without checking the certificate, or verified by the JVM. */
enum DbSsl {
  case Disabled, Trusted, System
}

/**
 * `migrateOnStart` applies pending Flyway migrations before the server starts. The timeouts are set on every
 * connection: Postgres cancels a statement running past `statementTimeout`, and ends a session left idle inside a
 * transaction past `idleInTransactionTimeout`, so neither can hold locks or a pool slot indefinitely.
 */
final case class DbConfig(
    host: String,
    port: Int,
    user: String,
    password: Option[Config.Secret],
    database: String,
    poolMax: Int,
    migrateOnStart: Boolean,
    ssl: DbSsl,
    statementTimeout: Duration,
    idleInTransactionTimeout: Duration
) {

  private def sslParams: String = ssl match {
    case DbSsl.Disabled => ""
    case DbSsl.Trusted  => "?sslmode=require&sslfactory=org.postgresql.ssl.NonValidatingFactory"
    case DbSsl.System   => "?sslmode=verify-full&sslfactory=org.postgresql.ssl.DefaultJavaSSLFactory"
  }

  def jdbcUrl: String = s"jdbc:postgresql://$host:$port/$database$sslParams"

  def migrationTarget: Migrations.Target = Migrations.Target(jdbcUrl, user, password.map(_.stringValue))
}

/**
 * On shutdown the server reports not-ready for `drainDelay` before it stops accepting connections, so load balancers
 * stop sending new requests first; requests in flight then get `shutdownTimeout`.
 */
final case class HttpConfig(
    host: String,
    port: Int,
    requestTimeout: Duration,
    idleTimeout: Duration,
    shutdownTimeout: Duration,
    maxBodyBytes: Int,
    corsOrigins: List[String],
    drainDelay: Duration
)

/** A reset token works once, within `passwordResetTtl`; an account is emailed at most one per `passwordResetCooldown`. */
final case class AuthConfig(
    jwtSecret: Config.Secret,
    issuer: String,
    tokenTtl: Duration,
    passwordResetTtl: Duration,
    passwordResetCooldown: Duration
)

/** `baseCurrency` is the reporting currency when a request names none. */
final case class LedgerConfig(baseCurrency: CurrencyCode)

/** The same environment variables as the cats app, with the same defaults. */
final case class AppConfig(db: DbConfig, http: HttpConfig, auth: AuthConfig, ledger: LedgerConfig)

object AppConfig {

  /** An environment variable, where an empty value counts as unset. */
  private def setting(name: String): Config[String] =
    Config.string(name).mapOrFail(v => if (v.isEmpty) Left(Config.Error.MissingData(Chunk(name), s"$name is empty")) else Right(v))

  private def invalid(name: String, message: String) = Config.Error.InvalidData(Chunk(name), message)

  /** `30s`, `5 min`, `1h`: the forms the cats app reads. */
  private def duration(name: String): Config[Duration] =
    setting(name).mapOrFail(s =>
      Try(scala.concurrent.duration.Duration(s)).toOption.collect { case d: scala.concurrent.duration.FiniteDuration =>
        Duration.fromScala(d)
      }
        .toRight(invalid(name, s"$name: expected a duration such as 30s, got $s"))
    )

  private def int(name: String): Config[Int] =
    setting(name).mapOrFail(s => s.toIntOption.toRight(invalid(name, s"$name: expected a number, got $s")))

  private def boolean(name: String): Config[Boolean] =
    setting(name).mapOrFail(s => s.toBooleanOption.toRight(invalid(name, s"$name: expected true or false, got $s")))

  private def ssl(name: String): Config[DbSsl] =
    setting(name).mapOrFail(_.toLowerCase match {
      case "disable" => Right(DbSsl.Disabled)
      case "trusted" => Right(DbSsl.Trusted)
      case "system"  => Right(DbSsl.System)
      case other     => Left(invalid(name, s"$name: expected disable, trusted or system, got $other"))
    })

  /** A comma-separated list; blank entries are dropped. */
  private def list(name: String): Config[List[String]] =
    setting(name).map(_.split(',').map(_.trim).filter(_.nonEmpty).toList).withDefault(Nil)

  /** At least [[Tokens.MinSecretBytes]], checked before it becomes a secret, so the error never shows the value. */
  private val jwtSecret: Config[Config.Secret] =
    setting("AUTH_JWT_SECRET").mapOrFail(s =>
      if (s.getBytes(UTF_8).length >= Tokens.MinSecretBytes) Right(Config.Secret(s))
      else Left(invalid("AUTH_JWT_SECRET", s"AUTH_JWT_SECRET must be at least ${Tokens.MinSecretBytes} bytes"))
    )

  private val db: Config[DbConfig] =
    (setting("DB_HOST").withDefault("localhost") ++
      int("DB_PORT").withDefault(5432) ++
      setting("DB_USER") ++
      setting("DB_PASSWORD").map(Config.Secret(_)).optional ++
      setting("DB_NAME") ++
      int("DB_POOL_MAX").withDefault(8) ++
      boolean("DB_MIGRATE_ON_START").withDefault(true) ++
      ssl("DB_SSL").withDefault(DbSsl.Disabled) ++
      duration("DB_STATEMENT_TIMEOUT").withDefault(30.seconds) ++
      duration("DB_IDLE_IN_TRANSACTION_TIMEOUT").withDefault(60.seconds)).map(DbConfig.apply)

  private val http: Config[HttpConfig] =
    (setting("HTTP_HOST").withDefault("0.0.0.0") ++
      int("HTTP_PORT").withDefault(8080) ++
      duration("HTTP_REQUEST_TIMEOUT").withDefault(30.seconds) ++
      duration("HTTP_IDLE_TIMEOUT").withDefault(60.seconds) ++
      duration("HTTP_SHUTDOWN_TIMEOUT").withDefault(20.seconds) ++
      int("HTTP_MAX_BODY_BYTES").withDefault(1024 * 1024) ++
      list("HTTP_CORS_ORIGINS") ++
      duration("HTTP_DRAIN_DELAY").withDefault(5.seconds)).map(HttpConfig.apply)

  private val auth: Config[AuthConfig] =
    (jwtSecret ++
      setting("AUTH_ISSUER").withDefault("moneystack") ++
      duration("AUTH_TOKEN_TTL").withDefault(1.hour) ++
      duration("AUTH_PASSWORD_RESET_TTL").withDefault(30.minutes) ++
      duration("AUTH_PASSWORD_RESET_COOLDOWN").withDefault(1.minute)).map(AuthConfig.apply)

  private val ledger: Config[LedgerConfig] =
    setting("LEDGER_BASE_CURRENCY")
      .mapOrFail(s => CurrencyCode.either(s).left.map(err => invalid("LEDGER_BASE_CURRENCY", s"LEDGER_BASE_CURRENCY: $err")))
      .withDefault(CurrencyCode.USD)
      .map(LedgerConfig.apply)

  /** Every setting; ZIO reports all the missing and malformed ones at once. */
  val config: Config[AppConfig] = (db ++ http ++ auth ++ ledger).map(AppConfig.apply)

  /** Read once at startup from the environment. */
  val layer: Layer[Config.Error, AppConfig] = ZLayer.fromZIO(ZIO.config(config))
}
