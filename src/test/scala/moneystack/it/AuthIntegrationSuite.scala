package moneystack.it

import moneystack.{App, Main}
import moneystack.config.*
import moneystack.domain.CurrencyCode
import moneystack.external.Mailer
import moneystack.http.Middleware

import cats.effect.*
import ciris.Secret
import com.comcast.ip4s.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.typelevel.ci.*
import org.typelevel.log4cats.noop.NoOpLogger
import skunk.Session
import skunk.implicits.*

import java.util.UUID
import scala.concurrent.duration.*

/** The whole app over one migrated database, called through its middleware as a client would. */
class AuthIntegrationSuite extends moneystack.testkit.PostgresSuite[HttpApp[IO]] {

  private val config = AppConfig(
    db = DbConfig("localhost", 5432, "test", None, "test", 4, migrateOnStart = false, DbSsl.Disabled, 30.seconds, 1.minute),
    http = HttpConfig(host"0.0.0.0", port"8080", 30.seconds, 1.minute, 1.second, 1024L * 1024, Nil, Duration.Zero),
    auth = AuthConfig(Secret("integration-test-secret-of-32-bytes!"), "moneystack", 1.hour, 30.minutes, Duration.Zero),
    telemetry = TelemetryConfig(enabled = false),
    ledger = LedgerConfig(CurrencyCode.USD)
  )

  def migrations: List[String] = Main.migrations

  /** Reset tokens the app "emailed", newest first. */
  private val mailed = Ref.unsafe[IO, List[(String, String)]](Nil)
  private val mailer = new Mailer[IO] {
    def sendPasswordReset(to: moneystack.domain.Email, token: String, expiresAt: java.time.Instant): IO[Unit] =
      mailed.update((to.value: String, token) :: _)
  }

  /** The token mailed to `email`; sending runs in the background, so this waits for it. */
  private def mailedTo(email: String): IO[String] =
    mailed.get.map(_.collectFirst { case (`email`, t) => t }).iterateUntil(_.isDefined).timeout(5.seconds).map(_.get)

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, HttpApp[IO]] =
    App.routes(config, pool, NoOpLogger[IO], mailer = Some(mailer)).map(r => Middleware[IO](config.http, NoOpLogger[IO])(r.orNotFound))

  // ---- client helpers ----

  private def call(method: Method, uri: Uri, token: Option[String] = None, body: Option[Json] = None): IO[(Status, Json)] = {
    val base     = Request[IO](method, uri)
    val withBody = body.fold(base)(base.withEntity(_))
    val req      = token.fold(withBody)(t => withBody.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, t))))
    env.run(req).flatMap(r => r.bodyText.compile.string.map(s => r.status -> io.circe.parser.parse(s).getOrElse(Json.Null)))
  }

  private def freshEmail: String = s"user-${UUID.randomUUID()}@example.com"

  private def signupBody(email: String, password: String = "correct horse battery"): Json =
    Json.obj("email" -> email.asJson, "password" -> password.asJson, "displayName" -> "Test".asJson, "locale" -> "en".asJson)

  /** Signs up a new user, returning their token and id. */
  private def signup(email: String = freshEmail): IO[(String, String)] =
    call(Method.POST, uri"/auth/signup", body = Some(signupBody(email))).map { (status, json) =>
      assertEquals(status, Status.Created, json.noSpaces)
      (json.hcursor.get[String]("token").toOption.get, json.hcursor.downField("user").get[String]("id").toOption.get)
    }

  private def promote(userId: String, role: String): IO[Unit] =
    sessions.use(_.execute(sql"UPDATE users SET role = '#$role' WHERE id = '#$userId'".command)).void

  private def str(json: Json, path: String*): Option[String] =
    path.init.foldLeft(json.hcursor: io.circe.ACursor)(_.downField(_)).get[String](path.last).toOption

  // ---- signup and login ----

  test("signup issues a bearer token, and every new account is an investor whatever it asks for") {
    val body = signupBody(freshEmail).deepMerge(Json.obj("role" -> "admin".asJson))
    call(Method.POST, uri"/auth/signup", body = Some(body)).map { (status, json) =>
      assertEquals(status, Status.Created)
      assertEquals(str(json, "tokenType"), Some("Bearer"))
      assertEquals(str(json, "user", "role"), Some("investor"))
      assert(json.hcursor.downField("user").downField("passwordHash").failed, "never serialise the hash")
    }
  }

  test("a second signup for an email is 409") {
    val email = freshEmail
    signup(email) >> assertIO(call(Method.POST, uri"/auth/signup", body = Some(signupBody(email))).map(_._1), Status.Conflict)
  }

  test("a short password is refused") {
    assertIO(call(Method.POST, uri"/auth/signup", body = Some(signupBody(freshEmail, "short"))).map(_._1), Status.BadRequest)
  }

  test("login answers a token for the right password and the same 401 otherwise") {
    val email                        = freshEmail
    def login(e: String, pw: String) =
      call(Method.POST, uri"/auth/login", body = Some(Json.obj("email" -> e.asJson, "password" -> pw.asJson)))
    for {
      _       <- signup(email)
      good    <- login(email, "correct horse battery")
      wrong   <- login(email, "wrong horse battery!")
      unknown <- login(freshEmail, "correct horse battery")
    } yield {
      assertEquals(good._1, Status.Ok)
      assert(str(good._2, "token").isDefined)
      assertEquals(wrong, unknown, "a wrong password and an unknown email must look alike")
      assertEquals(wrong._1, Status.Unauthorized)
    }
  }

  // ---- tokens ----

  test("no token, or a forged one, is 401 with a Bearer challenge") {
    for {
      none   <- env.run(Request[IO](Method.GET, uri"/auth/me"))
      forged <- call(Method.GET, uri"/auth/me", token = Some("eyJhbGciOiJub25lIn0.eyJzdWIiOiJ4In0."))
    } yield {
      assertEquals(none.status, Status.Unauthorized)
      assert(none.headers.get(ci"WWW-Authenticate").exists(_.head.value.startsWith("Bearer")))
      assertEquals(forged._1, Status.Unauthorized)
    }
  }

  test("the token identifies its user") {
    signup().flatMap { (token, id) =>
      assertIO(call(Method.GET, uri"/auth/me", token = Some(token)).map(r => str(r._2, "id")), Some(id))
    }
  }

  test("feature modules refuse a missing token with 401 too") {
    assertIO(call(Method.GET, uri"/budget/wallets").map(_._1), Status.Unauthorized) >>
      signup().flatMap(t => assertIO(call(Method.GET, uri"/budget/wallets", token = Some(t._1)).map(_._1), Status.Ok))
  }

  test("budget trash, import history, tag targets, rule actions and budget detail answer over HTTP") {
    signup().flatMap { (token, _) =>
      val t = Some(token)
      for {
        (_, wallet) <- call(
          Method.POST,
          uri"/budget/wallets",
          t,
          Some(Json.obj("name" -> "Main".asJson, "kind" -> "checking".asJson, "currency" -> "USD".asJson))
        )
        walletId = str(wallet, "id").get
        (rs, _) <- call(
          Method.POST,
          uri"/budget/rules",
          t,
          Some(Json.obj(
            "name"       -> "Car".asJson,
            "conditions" ->
              Json.arr(Json.obj("field" -> "title".asJson, "operator" -> "contains_any".asJson, "values" -> List("car").asJson)),
            "actions" -> Json.arr(Json.obj("type" -> "exclude_from_stats".asJson))
          ))
        )
        (_, tx) <- call(
          Method.POST,
          uri"/budget/transactions",
          t,
          Some(Json.obj(
            "walletId"    -> walletId.asJson,
            "kind"        -> "income".asJson,
            "amountMinor" -> 500_000.asJson,
            "date"        -> "2026-03-02".asJson,
            "title"       -> "Sold the car".asJson
          ))
        )
        txId = str(tx, "id").get
        (ds, _)    <- call(Method.DELETE, Uri.unsafeFromString(s"/budget/transactions/$txId"), t)
        (_, trash) <- call(Method.GET, uri"/budget/trash", t)
        (rr, back) <- call(Method.POST, Uri.unsafeFromString(s"/budget/trash/$txId/restore"), t)
        (ms, _)    <- call(Method.POST, Uri.unsafeFromString(s"/budget/trash/$txId/restore"), t)
        (_, tag)   <- call(Method.POST, uri"/budget/tags", t, Some(Json.obj("name" -> "Fun".asJson)))
        tagId = str(tag, "id").get
        (ts, target) <- call(Method.PUT, Uri.unsafeFromString(s"/budget/tags/$tagId/target"), t, Some(Json.obj("targetPct" -> 15.asJson)))
        (bs, _)      <- call(Method.PUT, Uri.unsafeFromString(s"/budget/tags/$tagId/target"), t, Some(Json.obj("targetPct" -> 150.asJson)))
        (tags, _)    <- call(Method.GET, uri"/budget/insights/tags?from=2026-03-01&to=2026-03-31&transfers=true", t)
        (is, imps)   <- call(Method.GET, uri"/budget/imports", t)
        (us, _)      <- call(Method.GET, uri"/budget/insights/unbudgeted?from=2026-03-01&to=2026-03-31", t)
        (_, budget)  <- call(
          Method.POST,
          uri"/budget/budgets",
          t,
          Some(Json.obj(
            "name"        -> "All".asJson,
            "amountMinor" -> 10_000.asJson,
            "currency"    -> "USD".asJson,
            "recurrence"  -> "monthly".asJson,
            "startDate"   -> "2026-01-01".asJson
          ))
        )
        budgetId = str(budget, "id").get
        (avs, avg) <- call(Method.GET, Uri.unsafeFromString(s"/budget/budgets/$budgetId/averages?asOf=2026-03-15"), t)
        (bts, bt)  <- call(Method.GET, Uri.unsafeFromString(s"/budget/budgets/$budgetId/transactions?asOf=2026-03-15"), t)
        (es, _)    <- call(Method.DELETE, uri"/budget/trash", t)
      } yield {
        assertEquals((rs, ds, rr, ms), (Status.Created, Status.NoContent, Status.Ok, Status.NotFound))
        assertEquals(tx.hcursor.get[Boolean]("excludeFromStats"), Right(true), "the rule excluded it")
        assertEquals(trash.hcursor.downN(0).downField("transaction").get[String]("id"), Right(txId))
        assertEquals(str(back, "id"), Some(txId))
        assertEquals((ts, target.hcursor.get[BigDecimal]("targetPct")), (Status.Ok, Right(BigDecimal(15))))
        assertEquals((bs, tags, is, imps), (Status.BadRequest, Status.Ok, Status.Ok, Json.arr()))
        assertEquals((us, avs, bts, es), (Status.Ok, Status.Ok, Status.Ok, Status.Ok))
        assertEquals(avg.hcursor.get[Int]("periods"), Right(2))
        assertEquals(bt.hcursor.downField("transactions").as[List[Json]].map(_.size), Right(0), "income isn't spending")
      }
    }
  }

  // ---- roles and ownership ----

  test("an investor may not use admin routes") {
    signup().flatMap { (token, _) =>
      val plan = Json.obj(
        "code"       -> "x".asJson,
        "name"       -> "X".asJson,
        "priceMinor" -> 100.asJson,
        "currency"   -> "USD".asJson,
        "interval"   -> "monthly".asJson,
        "active"     -> true.asJson
      )
      assertIO(call(Method.POST, uri"/admin/plans", token = Some(token), body = Some(plan)).map(_._1), Status.Forbidden)
    }
  }

  test("an admin changes a role, and it applies to tokens already issued") {
    for {
      (adminToken, adminId) <- signup()
      _                     <- promote(adminId, "admin")
      (userToken, userId)   <- signup()
      before                <- call(Method.GET, uri"/accountant/users" / userId / "payments", token = Some(userToken))
      changed               <- call(
        Method.PUT,
        uri"/admin/users" / userId / "role",
        token = Some(adminToken),
        body = Some(Json.obj("role" -> "accountant".asJson))
      )
      after <- call(Method.GET, uri"/accountant/users" / userId / "payments", token = Some(userToken))
    } yield {
      assertEquals(before._1, Status.Forbidden)
      assertEquals(str(changed._2, "role"), Some("accountant"))
      assertEquals(after._1, Status.Ok)
    }
  }

  test("an investor cannot see or change another investor's portfolio") {
    val portfolio = Json.obj("name" -> "Mine".asJson, "baseCurrency" -> "USD".asJson)
    val holding   = Json.obj("ticker" -> "AAPL".asJson, "exchange" -> "NASDAQ".asJson, "quantity" -> 1.asJson, "avgCostUnit" -> 1.asJson)
    for {
      (owner, _) <- signup()
      (other, _) <- signup()
      created    <- call(Method.POST, uri"/investor/portfolios", token = Some(owner), body = Some(portfolio))
      pid = str(created._2, "id").get
      mine   <- call(Method.GET, uri"/investor/portfolios" / pid / "valuation", token = Some(owner))
      theirs <- call(Method.GET, uri"/investor/portfolios" / pid / "valuation", token = Some(other))
      write  <- call(Method.POST, uri"/investor/portfolios" / pid / "holdings", token = Some(other), body = Some(holding))
    } yield {
      assertEquals(created._1, Status.Created)
      assertEquals(mine._1, Status.Ok)
      assertEquals(theirs._1, Status.NotFound)
      assertEquals(write._1, Status.NotFound)
    }
  }

  // ---- revocation ----

  private def login(email: String, password: String) =
    call(Method.POST, uri"/auth/login", body = Some(Json.obj("email" -> email.asJson, "password" -> password.asJson)))

  test("changing the password revokes earlier tokens and answers a working one") {
    val email = freshEmail
    val body  = Json.obj("currentPassword" -> "correct horse battery".asJson, "newPassword" -> "a new horse battery".asJson)
    for {
      (old, _) <- signup(email)
      wrong    <-
        call(Method.POST, uri"/auth/password", token = Some(old), body = Some(body.deepMerge(Json.obj("currentPassword" -> "nope".asJson))))
      changed  <- call(Method.POST, uri"/auth/password", token = Some(old), body = Some(body))
      oldNow   <- call(Method.GET, uri"/auth/me", token = Some(old))
      fresh    <- call(Method.GET, uri"/auth/me", token = str(changed._2, "token"))
      newLogin <- login(email, "a new horse battery")
    } yield {
      assertEquals(wrong._1, Status.Forbidden)
      assertEquals(changed._1, Status.Ok)
      assertEquals(oldNow._1, Status.Unauthorized)
      assertEquals(fresh._1, Status.Ok)
      assertEquals(newLogin._1, Status.Ok)
    }
  }

  test("a forgotten password is reset once with the mailed token, which also signs out other devices") {
    val email                            = freshEmail
    def forgot(e: String)                = call(Method.POST, uri"/auth/password/forgot", body = Some(Json.obj("email" -> e.asJson)))
    def reset(token: String, pw: String) =
      call(Method.POST, uri"/auth/password/reset", body = Some(Json.obj("token" -> token.asJson, "newPassword" -> pw.asJson)))
    for {
      (old, _) <- signup(email)
      unknown  <- forgot(freshEmail)
      known    <- forgot(email)
      first    <- mailedTo(email)
      _        <- forgot(email)
      token    <- mailed.get.map(_.collect { case (`email`, t) => t }).iterateUntil(_.size == 2).timeout(5.seconds).map(_.head)
      stale    <- reset(first, "a brand new password")
      weak     <- reset(token, "short")
      forged   <- reset("not-a-token", "a brand new password")
      done     <- reset(token, "a brand new password")
      again    <- reset(token, "yet another password")
      oldNow   <- call(Method.GET, uri"/auth/me", token = Some(old))
      fresh    <- call(Method.GET, uri"/auth/me", token = str(done._2, "token"))
      newLogin <- login(email, "a brand new password")
      stored   <- sessions.use(_.unique(sql"SELECT count(*) FROM password_resets WHERE token_hash = '#$token'".query(skunk.codec.all.int8)))
    } yield {
      assertEquals((unknown._1, known._1), (Status.Accepted, Status.Accepted), "the same answer whether or not the account exists")
      assertEquals(stale._1, Status.BadRequest, "asking again replaces the earlier token")
      assertEquals(weak._1, Status.BadRequest)
      assertEquals(forged._1, Status.BadRequest)
      assertEquals(done._1, Status.Ok, "a refused weak password must not use the token up")
      assertEquals(again._1, Status.BadRequest, "a token works once")
      assertEquals(oldNow._1, Status.Unauthorized)
      assertEquals(fresh._1, Status.Ok)
      assertEquals(newLogin._1, Status.Ok)
      assertEquals(stored, 0L, "only a hash of the token is stored")
    }
  }

  test("an account is emailed one reset token per cooldown, and the earlier one keeps working") {
    val resets = moneystack.db.PasswordResets.make[IO](sessions)
    val hash   = (c: Char) => c.toString * 64
    for {
      (_, id) <- signup()
      user = moneystack.domain.UserId.assume(UUID.fromString(id))
      now    <- IO.realTimeInstant
      first  <- resets.create(user, hash('a'), now.plusSeconds(600), now, 1.minute)
      second <- resets.create(user, hash('b'), now.plusSeconds(600), now.plusSeconds(20), 1.minute)
      kept   <- resets.consume(hash('a'), now.plusSeconds(21))
      later  <- resets.create(user, hash('c'), now.plusSeconds(600), now.plusSeconds(61), 1.minute)
      b      <- resets.consume(hash('b'), now.plusSeconds(62))
      c      <- resets.consume(hash('c'), now.plusSeconds(62))
    } yield {
      assertEquals((first, second, later), (true, false, true))
      assertEquals(kept, Some(user), "the token already sent still works")
      assertEquals(b, None, "the refused one was never stored")
      assertEquals(c, Some(user))
    }
  }

  test("security events are recorded, and only an admin can read them") {
    val email                                             = freshEmail
    def audit(token: String, user: Option[String] = None) =
      call(Method.GET, user.fold(uri"/admin/audit")(u => uri"/admin/audit".withQueryParam("user", u)), token = Some(token))
    for {
      (token, id)           <- signup(email)
      (adminToken, adminId) <- signup()
      _                     <- promote(adminId, "admin")
      _                     <- login(email, "wrong horse battery!")
      _                     <- env.run(
        Request[IO](Method.POST, uri"/auth/login").putHeaders(Header.Raw(ci"X-Forwarded-For", "203.0.113.9"))
          .withEntity(Json.obj("email" -> email.asJson, "password" -> "correct horse battery".asJson))
      )
      investor <- audit(token)
      _    <- call(Method.PUT, uri"/admin/users" / id / "role", token = Some(adminToken), body = Some(Json.obj("role" -> "analyst".asJson)))
      _    <- call(Method.POST, uri"/auth/logout-all", token = Some(token))
      mine <- audit(adminToken, Some(id))
      bad  <- audit(adminToken, Some("nope"))
      all  <- audit(adminToken)
    } yield {
      val events = mine._2.asArray.get.toList
      assertEquals(investor._1, Status.Forbidden)
      assertEquals(bad._1, Status.BadRequest)
      assertEquals(
        events.flatMap(e => str(e, "action")),
        List("tokens.revoked", "role.changed", "login.succeeded", "login.failed", "signup"),
        "newest first"
      )
      val role = events(1)
      assertEquals((str(role, "actorId"), str(role, "subjectId"), str(role, "detail")), (Some(adminId), Some(id), Some("role=analyst")))
      assertEquals(str(events(2), "forwardedFor"), Some("203.0.113.9"))
      assert(events.forall(e => str(e, "requestId").exists(_.nonEmpty)))
      assert(all._2.asArray.get.size > events.size, "without a filter it covers every account")
    }
  }

  test("signing out everywhere revokes every token the user holds") {
    val email = freshEmail
    for {
      (first, _) <- signup(email)
      second     <- login(email, "correct horse battery").map(r => str(r._2, "token").get)
      out        <- call(Method.POST, uri"/auth/logout-all", token = Some(second))
      a          <- call(Method.GET, uri"/auth/me", token = Some(first))
      b          <- call(Method.GET, uri"/auth/me", token = Some(second))
    } yield {
      assertEquals(out._1, Status.NoContent)
      assertEquals((a._1, b._1), (Status.Unauthorized, Status.Unauthorized))
    }
  }
}
