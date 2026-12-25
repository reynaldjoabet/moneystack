package moneystack.it

import moneystack.external.SandboxMailer
import moneystack.http.HealthRoutes

import io.circe.Json
import io.circe.syntax.*
import zio.*
import zio.http.*
import zio.test.*

import TestApp.*

object AuthIntegrationSpec extends ZIOSpecDefault {

  private val password = "correct horse battery"

  private def signupBody(email: String, pw: String = password): Json =
    Json.obj("email" -> email.asJson, "password" -> pw.asJson, "displayName" -> "Ada".asJson, "locale" -> "en".asJson)

  private def signup(email: String): RIO[Routes[Any, Response], String] =
    sendJson(Method.POST, "/auth/signup", signupBody(email)).map(_.str("token"))

  private def login(email: String, pw: String) =
    sendJson(Method.POST, "/auth/login", Json.obj("email" -> email.asJson, "password" -> pw.asJson))

  def spec = suite("auth, over Postgres")(
    test("signup answers a session that /auth/me accepts") {
      for {
        created <- sendJson(Method.POST, "/auth/signup", signupBody("ada@example.com"))
        me      <- get("/auth/me", Some(created.str("token")))
      } yield assertTrue(
        created.status == Status.Created,
        created.str("tokenType") == "Bearer",
        me.status == Status.Ok,
        me.str("email") == "ada@example.com",
        me.json.hcursor.downField("passwordHash").failed
      )
    },
    test("refused: signing up twice with one email") {
      signup("ada@example.com") *> sendJson(Method.POST, "/auth/signup", signupBody("ada@example.com")).map(a =>
        assertTrue(a.status == Status.Conflict, a.str("error") == "email already registered")
      )
    },
    test("refused: two signups for one email at once; exactly one wins") {
      ZIO.foreachPar(1 to 8)(_ => sendJson(Method.POST, "/auth/signup", signupBody("race@example.com"))).map { answers =>
        assertTrue(answers.count(_.status == Status.Created) == 1, answers.count(_.status == Status.Conflict) == 7)
      }
    },
    test("refused: a short password") {
      sendJson(Method.POST, "/auth/signup", signupBody("ada@example.com", "short")).map(a => assertTrue(a.status == Status.BadRequest))
    },
    test("login works with the right password") {
      signup("ada@example.com") *> login("ada@example.com", password).map(a => assertTrue(a.status == Status.Ok, a.str("token").nonEmpty))
    },
    test("refused: login with the wrong password, with the Bearer challenge") {
      signup("ada@example.com") *> login("ada@example.com", "wrong password!!").map(a =>
        assertTrue(a.status == Status.Unauthorized, a.headers.get("WWW-Authenticate").exists(_.startsWith("Bearer")))
      )
    },
    test("refused: login for an unknown email, with the same answer") {
      login("nobody@example.com", password).map(a =>
        assertTrue(a.status == Status.Unauthorized, a.str("error") == "invalid email or password")
      )
    },
    test("refused: /auth/me without a token, and with a made-up one") {
      for {
        none  <- get("/auth/me")
        wrong <- get("/auth/me", Some("not.a.token"))
      } yield assertTrue(none.status == Status.Unauthorized, wrong.status == Status.Unauthorized)
    },
    test("changing the password revokes earlier tokens and answers a working one") {
      for {
        old     <- signup("ada@example.com")
        changed <- sendJson(
          Method.POST,
          "/auth/password",
          Json.obj("currentPassword" -> password.asJson, "newPassword" -> "another long password".asJson),
          Some(old)
        )
        withOld <- get("/auth/me", Some(old))
        withNew <- get("/auth/me", Some(changed.str("token")))
      } yield assertTrue(changed.status == Status.Ok, withOld.status == Status.Unauthorized, withNew.status == Status.Ok)
    },
    test("refused: changing the password with the wrong current one") {
      for {
        token <- signup("ada@example.com")
        a     <- sendJson(
          Method.POST,
          "/auth/password",
          Json.obj("currentPassword" -> "not the password".asJson, "newPassword" -> "another long password".asJson),
          Some(token)
        )
      } yield assertTrue(a.status == Status.Forbidden)
    },
    test("logout-all revokes every token") {
      for {
        first  <- signup("ada@example.com")
        second <- login("ada@example.com", password).map(_.str("token"))
        out    <- send(Request.post("/auth/logout-all", Body.empty).addHeader(Header.Authorization.Bearer(second)))
        a      <- get("/auth/me", Some(first))
        b      <- get("/auth/me", Some(second))
      } yield assertTrue(out.status == Status.NoContent, a.status == Status.Unauthorized, b.status == Status.Unauthorized)
    },
    test("a reset token sets a new password once; refused the second time") {
      for {
        _      <- signup("ada@example.com")
        forgot <- sendJson(Method.POST, "/auth/password/forgot", Json.obj("email" -> "ada@example.com".asJson))
        mailer <- ZIO.service[SandboxMailer]
        token  <- mailer.sent.map(_.headOption.map(_.token)).repeatUntil(_.isDefined).map(_.get)
        body = Json.obj("token" -> token.asJson, "newPassword" -> "a brand new password".asJson)
        first  <- sendJson(Method.POST, "/auth/password/reset", body)
        second <- sendJson(Method.POST, "/auth/password/reset", body)
        logged <- login("ada@example.com", "a brand new password")
      } yield assertTrue(
        forgot.status == Status.Accepted,
        first.status == Status.Ok,
        second.status == Status.BadRequest,
        logged.status == Status.Ok
      )
    },
    test("refused: one reset token used by many requests at once; exactly one succeeds") {
      for {
        _      <- signup("ada@example.com")
        _      <- sendJson(Method.POST, "/auth/password/forgot", Json.obj("email" -> "ada@example.com".asJson))
        mailer <- ZIO.service[SandboxMailer]
        token  <- mailer.sent.map(_.headOption.map(_.token)).repeatUntil(_.isDefined).map(_.get)
        body = Json.obj("token" -> token.asJson, "newPassword" -> "a brand new password".asJson)
        answers <- ZIO.foreachPar(1 to 8)(_ => sendJson(Method.POST, "/auth/password/reset", body))
      } yield assertTrue(answers.count(_.status == Status.Ok) == 1)
    },
    test("forgot answers an unknown email exactly as a known one") {
      for {
        _       <- signup("ada@example.com")
        known   <- sendJson(Method.POST, "/auth/password/forgot", Json.obj("email" -> "ada@example.com".asJson))
        unknown <- sendJson(Method.POST, "/auth/password/forgot", Json.obj("email" -> "nobody@example.com".asJson))
      } yield assertTrue(known.status == Status.Accepted, unknown.status == known.status, unknown.json == known.json)
    },
    test("while draining, ready is 503 and live is 200") {
      for {
        draining <- ZIO.service[HealthRoutes.Draining]
        before   <- get("/health/ready")
        _        <- draining.flag.set(true)
        ready    <- get("/health/ready")
        live     <- get("/health/live")
      } yield assertTrue(before.status == Status.Ok, ready.status == Status.ServiceUnavailable, live.status == Status.Ok)
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
