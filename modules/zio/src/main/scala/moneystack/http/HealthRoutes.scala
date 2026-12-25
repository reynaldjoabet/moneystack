package moneystack.http

import moneystack.platform.JsonHelper

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.http.*

/**
 * Probes for orchestrators. Liveness only says the process answers; readiness also needs Postgres to answer within
 * `timeout`, and is 503 otherwise. Once `draining` (shutdown has begun), readiness is 503 so traffic moves elsewhere
 * while every other route still answers.
 */
final class HealthRoutes(xa: TransactorZIO, draining: Ref[Boolean]) {

  private val timeout = 2.seconds

  // `.disconnect` first: the query runs on a blocking thread, and the timeout must not wait for it to give up.
  private val databaseUp: UIO[Boolean] =
    xa.connect(sql"SELECT 1".query[Int].run()).disconnect.timeout(timeout).fold(_ => false, _.isDefined)

  private val ok = JsonHelper.ok(Map("status" -> "ok"))

  private val ready: UIO[Response] =
    draining.get.flatMap {
      case true  => ZIO.succeed(JsonHelper.respond(Status.ServiceUnavailable, Map("status" -> "draining")))
      case false =>
        databaseUp.map {
          case true  => JsonHelper.ok(Map("status" -> "ok", "database" -> "up"))
          case false => JsonHelper.respond(Status.ServiceUnavailable, Map("status" -> "unavailable", "database" -> "down"))
        }
    }

  val routes: Routes[Any, Response] = Routes(
    Method.GET / "health"           -> Handler.succeed(ok),
    Method.GET / "health" / "live"  -> Handler.succeed(ok),
    Method.GET / "health" / "ready" -> Handler.fromZIO(ready)
  )
}

object HealthRoutes {

  /** Set when shutdown begins; `/health/ready` then answers 503. */
  final case class Draining(flag: Ref[Boolean])

  val draining: ULayer[Draining] = ZLayer(Ref.make(false).map(Draining(_)))

  val layer: URLayer[TransactorZIO & Draining, HealthRoutes] =
    ZLayer.fromFunction((xa: TransactorZIO, d: Draining) => HealthRoutes(xa, d.flag))
}
