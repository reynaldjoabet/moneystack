package moneystack.it

import moneystack.accounting.AccountingModule
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.external.SandboxNotifications
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import io.circe.Json
import io.circe.syntax.*
import zio.*
import zio.http.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

import TestApp.*

/**
 * The whole app over HTTP: who may call which routes (401 without a token, 403 for the wrong role, 404 for someone
 * else's rows), the statuses domain errors map to, and the root app's investor, analyst, admin and billing routes.
 */
object AppRoutesIntegrationSpec extends ZIOSpecDefault {

  private final case class Caller(token: String, id: String) {
    def auth: Option[String] = Some(token)
  }

  /** A new user holding `role`, promoted in SQL as the README says the first admin is. */
  private def caller(role: String): RIO[Routes[Any, Response] & TransactorZIO, Caller] = {
    val email = s"${UUID.randomUUID()}@example.com"
    val body  = Json.obj(
      "email"       -> email.asJson,
      "password"    -> "correct horse battery".asJson,
      "displayName" -> "Ada".asJson,
      "locale"      -> "en".asJson
    )
    for {
      session <- sendJson(Method.POST, "/auth/signup", body)
      _ <- ZIO.serviceWithZIO[TransactorZIO](xa => Db.connect(xa)(sql"UPDATE users SET role = $role WHERE email = $email".update.run()))
    } yield Caller(session.str("token"), session.str("user", "id"))
  }

  private def items(a: Answer): List[Json] = a.json.asArray.fold(List.empty[Json])(_.toList)

  def spec = suite("app routes, over Postgres")(
    test("refused: accountant routes without a token (401) and for an investor (403)") {
      for {
        investor   <- caller("investor")
        accountant <- caller("accountant")
        none       <- get("/accountant/ledger/accounts")
        wrong      <- get("/accountant/ledger/accounts", investor.auth)
        right      <- get("/accountant/ledger/accounts", accountant.auth)
      } yield assertTrue(
        none.status == Status.Unauthorized,
        none.headers.get("WWW-Authenticate").exists(_.startsWith("Bearer")),
        wrong.status == Status.Forbidden,
        right.status == Status.Ok,
        items(right).size == SystemAccounts.all.size
      )
    },
    test("accounting errors answer their statuses: 409 for a taken code, 404 for a missing document, 204 and 400") {
      for {
        a     <- caller("accountant")
        taken <- sendJson(
          Method.POST,
          "/accountant/ledger/accounts",
          Json.obj("code" -> "1000".asJson, "name" -> "Second cash".asJson, "accountType" -> "cash".asJson),
          a.auth
        )
        missing <- get(s"/accountant/invoices/${UUID.randomUUID()}", a.auth)
        noLock  <- get("/accountant/ledger/lock", a.auth)
        badCcy  <- get("/accountant/ledger/rates/usd1", a.auth)
        noAcct  <- get("/accountant/reconciliations", a.auth)
      } yield assertTrue(
        taken.status == Status.Conflict,
        missing.status == Status.NotFound,
        noLock.status == Status.NoContent,
        badCcy.status == Status.BadRequest,
        noAcct.status == Status.BadRequest
      )
    },
    test("refused: another user's portfolio account, in the portfolio module") {
      for {
        me      <- caller("investor")
        you     <- caller("investor")
        created <- sendJson(
          Method.POST,
          "/portfolio/accounts",
          Json.obj("name" -> "Mine".asJson, "kind" -> "brokerage".asJson, "currency" -> "USD".asJson),
          me.auth
        )
        id = created.str("id")
        listed <- get("/portfolio/accounts", you.auth)
        toggle <- sendJson(Method.POST, s"/portfolio/accounts/$id/active", Json.obj("active" -> false.asJson), you.auth)
      } yield assertTrue(created.status == Status.Created, items(listed).isEmpty, toggle.status == Status.NotFound)
    },
    test("investor portfolios: the owner values them; someone else gets 404, an analyst 403") {
      for {
        me      <- caller("investor")
        you     <- caller("investor")
        analyst <- caller("analyst")
        p <- sendJson(Method.POST, "/investor/portfolios", Json.obj("name" -> "Long term".asJson, "baseCurrency" -> "USD".asJson), me.auth)
        pid = p.str("id")
        held <- sendJson(
          Method.POST,
          s"/investor/portfolios/$pid/holdings",
          Json.obj("ticker" -> "AAPL".asJson, "exchange" -> "NASDAQ".asJson, "quantity" -> 10.asJson, "avgCostUnit" -> 150.asJson),
          me.auth
        )
        mine   <- get(s"/investor/portfolios/$pid/valuation", me.auth)
        theirs <- get(s"/investor/portfolios/$pid/valuation", you.auth)
        role   <- get("/investor/portfolios", analyst.auth)
      } yield assertTrue(
        p.status == Status.Created,
        held.status == Status.Created,
        mine.status == Status.Ok,
        mine.json.hcursor.downField("totalCostBasisMinor").as[Long].contains(150_000L),
        theirs.status == Status.NotFound,
        role.status == Status.Forbidden
      )
    },
    test("models must add up to 100%; a published recommendation notifies the model's followers") {
      for {
        analyst  <- caller("analyst")
        investor <- caller("investor")
        alloc = (ticker: String, bps: Int) =>
          Json.obj(
            "modelPortfolioId" -> UUID.randomUUID().asJson,
            "ticker"           -> ticker.asJson,
            "exchange"         -> "NYSE".asJson,
            "weightBps"        -> bps.asJson
          )
        model = (allocations: List[Json]) =>
          Json.obj("name" -> "Balanced".asJson, "strategy" -> "balanced".asJson, "allocations" -> Json.fromValues(allocations))
        short <- sendJson(Method.POST, "/analyst/models", model(List(alloc("VTI", 6000), alloc("BND", 3000))), analyst.auth)
        made  <- sendJson(Method.POST, "/analyst/models", model(List(alloc("VTI", 6000), alloc("BND", 4000))), analyst.auth)
        mid = made.str("id")
        listed <- get("/models")
        _      <- sendJson(
          Method.POST,
          "/investor/portfolios",
          Json.obj("name" -> "Follower".asJson, "baseCurrency" -> "USD".asJson, "backedBy" -> mid.asJson),
          investor.auth
        )
        rec <- sendJson(
          Method.POST,
          "/analyst/recommendations",
          Json.obj(
            "modelId"   -> mid.asJson,
            "ticker"    -> "VTI".asJson,
            "exchange"  -> "NYSE".asJson,
            "action"    -> "buy".asJson,
            "rationale" -> "Cheap".asJson
          ),
          analyst.auth
        )
        sandbox <- ZIO.service[SandboxNotifications]
        // The worker sends in the background: wait until it has, within the suite's timeout.
        pushes <- (ZIO.yieldNow *> sandbox.pushes).repeatUntil(_.nonEmpty)
      } yield assertTrue(
        short.status == Status.BadRequest,
        short.str("error").startsWith("AllocationsNotFullyWeighted(9000)"),
        made.status == Status.Created,
        items(listed).exists(_.hcursor.downField("id").as[String].contains(mid)),
        rec.status == Status.Created,
        pushes.map(_.userId.value.toString) == List(investor.id)
      )
    },
    test("an admin changes a role, which is audited; anyone else is refused") {
      for {
        admin    <- caller("admin")
        investor <- caller("investor")
        refused  <- sendJson(Method.PUT, s"/admin/users/${investor.id}/role", Json.obj("role" -> "admin".asJson), investor.auth)
        changed  <- sendJson(Method.PUT, s"/admin/users/${investor.id}/role", Json.obj("role" -> "analyst".asJson), admin.auth)
        unknown  <- sendJson(Method.PUT, s"/admin/users/${UUID.randomUUID()}/role", Json.obj("role" -> "analyst".asJson), admin.auth)
        events   <- get(s"/admin/audit?user=${investor.id}", admin.auth)
        badUser  <- get("/admin/audit?user=nope", admin.auth)
      } yield assertTrue(
        refused.status == Status.Forbidden,
        changed.status == Status.Ok,
        changed.str("role") == "analyst",
        unknown.status == Status.NotFound,
        items(events).exists(e => e.hcursor.downField("action").as[String].contains("role.changed")),
        badUser.status == Status.BadRequest
      )
    },
    test("subscribing charges the plan, records the payment and posts its revenue to the ledger") {
      for {
        admin      <- caller("admin")
        investor   <- caller("investor")
        accountant <- caller("accountant")
        plan       <- sendJson(
          Method.POST,
          "/admin/plans",
          Json.obj(
            "code"       -> "pro".asJson,
            "name"       -> "Pro".asJson,
            "priceMinor" -> 1_999.asJson,
            "currency"   -> "USD".asJson,
            "interval"   -> "monthly".asJson,
            "active"     -> true.asJson
          ),
          admin.auth
        )
        sub      <- sendJson(Method.POST, "/investor/subscribe", Json.obj("planId" -> plan.str("id").asJson), investor.auth)
        noPlan   <- sendJson(Method.POST, "/investor/subscribe", Json.obj("planId" -> UUID.randomUUID().asJson), investor.auth)
        payments <- get(s"/accountant/users/${investor.id}/payments", accountant.auth)
        badId    <- get("/accountant/users/nope/payments", accountant.auth)
        tb       <- ZIO.serviceWithZIO[AccountingModule](_.ledger.trialBalance(LocalDate.of(2100, 1, 1)))
      } yield assertTrue(
        plan.status == Status.Created,
        sub.status == Status.Created,
        sub.str("status") == "active",
        noPlan.status == Status.BadRequest,
        noPlan.str("error") == "PlanNotFound",
        items(payments).size == 1,
        badId.status == Status.BadRequest,
        tb.rows.find(_.accountId == SystemAccounts.SubscriptionRevenue.id).map(_.creditMinor.value: Long).contains(1_999L)
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
