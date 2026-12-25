package moneystack.http

import moneystack.auth.{Passwords, Tokens}
import moneystack.db.{AuditLog, Users}
import moneystack.domain.*
import moneystack.http.AuthJson.{*, given}
import moneystack.platform.HttpSupport.{bad, unauthorized, Handled}
import moneystack.platform.JsonHelper

import zio.*
import zio.http.*

import java.util.UUID

/**
 * Sign-up, login and passwords: the same paths, bodies and answers as the cats app's auth routes. Called `AuthRoutes`
 * rather than `Routes`, which would hide `zio.http.Routes`.
 */
final class AuthRoutes(
    users: Users,
    tokens: Tokens,
    passwords: Passwords,
    principal: Principal,
    resets: moneystack.service.PasswordResetService,
    audit: AuditLog
) {

  private def origin(req: Request): AuditLog.Origin =
    AuditLog.Origin(moneystack.http.Middleware.requestId(req), req.rawHeader("X-Forwarded-For"))

  private def session(u: User): UIO[AuthSession] =
    tokens.issue(u.id, u.tokenVersion).map(t => AuthSession(t.token, t.expiresAt, u))

  /** Runs `f` for any signed-in caller, 401 otherwise. */
  private def signedIn(req: Request)(f: User => Handled): Handled =
    principal.user(req).flatMap(_.fold(_ => ZIO.succeed(unauthorized), f))

  private val emailTaken = JsonHelper.error(Status.Conflict, "email already registered")

  private def signup(req: Request): Handled =
    JsonHelper.body[SignupBody](req).flatMap { b =>
      ZIO.fromEither(Passwords.validate(b.password)).mapError(bad).flatMap { pw =>
        users.findByEmail(b.email).flatMap {
          case Some(_) => ZIO.succeed(emailTaken)
          case None    =>
            for {
              hash <- passwords.hash(pw)
              now  <- Clock.instant
              u = User(UserId.assume(UUID.randomUUID()), b.email, hash, b.displayName, Role.Investor, b.locale, None, now)
              // Two signups for one email can both pass the lookup; the unique index decides.
              resp <- users.create(u).flatMap {
                case None        => ZIO.succeed(emailTaken)
                case Some(saved) =>
                  audit.record(AuditLog.Signup, origin(req), Some(saved.id), Some(saved.id)) *>
                    session(saved).map(JsonHelper.created(_))
              }
            } yield resp
        }
      }
    }

  private def login(req: Request): Handled =
    JsonHelper.body[LoginBody](req).flatMap { b =>
      for {
        found <- users.findByEmail(b.email)
        ok    <- passwords.verify(b.password, found.map(_.passwordHash))
        _     <- audit.record(if (ok) AuditLog.LoginSucceeded else AuditLog.LoginFailed, origin(req), None, found.map(_.id))
        resp  <- found.filter(_ => ok) match {
          case Some(u) => session(u).map(JsonHelper.ok(_))
          case None    =>
            ZIO.succeed(
              JsonHelper.error(Status.Unauthorized, "invalid email or password")
                .addHeader(Header.WWWAuthenticate.Bearer(realm = "moneystack"))
            )
        }
      } yield resp
    }

  // Revokes every token issued so far, this one included, and answers a fresh one for this client.
  private def changePassword(req: Request): Handled =
    signedIn(req) { u =>
      JsonHelper.body[ChangePasswordBody](req).flatMap { b =>
        passwords.verify(b.currentPassword, Some(u.passwordHash)).flatMap {
          case false =>
            audit.record(AuditLog.PasswordChangeRefused, origin(req), Some(u.id), Some(u.id))
              .as(JsonHelper.error(Status.Forbidden, "current password is wrong"))
          case true =>
            ZIO.fromEither(Passwords.validate(b.newPassword)).mapError(bad).flatMap { pw =>
              passwords.hash(pw).flatMap(users.setPassword(u.id, _)).flatMap {
                case Some(updated) =>
                  audit.record(AuditLog.PasswordChanged, origin(req), Some(u.id), Some(u.id)) *>
                    session(updated).map(JsonHelper.ok(_))
                case None => ZIO.succeed(unauthorized)
              }
            }
        }
      }
    }

  // Always 202, whether or not the email has an account.
  private def forgot(req: Request): Handled =
    JsonHelper.body[ForgotPasswordBody](req).flatMap(b => resets.request(b.email, origin(req))).as(Response.status(Status.Accepted))

  // Trades a reset token for a new password. Like a password change, it revokes every earlier token.
  private def reset(req: Request): Handled =
    JsonHelper.body[ResetPasswordBody](req).flatMap { b =>
      resets.reset(b.token, b.newPassword).flatMap {
        case Left(err) => audit.record(AuditLog.PasswordResetRefused, origin(req), None, None).as(bad(err))
        case Right(u)  => audit.record(AuditLog.PasswordReset, origin(req), None, Some(u.id)) *> session(u).map(JsonHelper.ok(_))
      }
    }

  // Signs the user out on every device: all their tokens stop working.
  private def logoutAll(req: Request): Handled =
    signedIn(req)(u =>
      users.revokeTokens(u.id) *> audit.record(AuditLog.TokensRevoked, origin(req), Some(u.id), Some(u.id))
        .as(Response.status(Status.NoContent))
    )

  val routes: Routes[Any, Response] = Routes(
    Method.POST / "auth" / "signup"   -> handler(signup),
    Method.POST / "auth" / "login"    -> handler(login),
    Method.GET / "auth" / "me"        -> handler((req: Request) => signedIn(req)(u => ZIO.succeed(JsonHelper.ok(u)(using userEncoder)))),
    Method.POST / "auth" / "password" -> handler(changePassword),
    Method.POST / "auth" / "password" / "forgot" -> handler(forgot),
    Method.POST / "auth" / "password" / "reset"  -> handler(reset),
    Method.POST / "auth" / "logout-all"          -> handler(logoutAll)
  )
}

object AuthRoutes {
  val layer: URLayer[
    Users & Tokens & Passwords & Principal & moneystack.service.PasswordResetService & AuditLog,
    AuthRoutes
  ] = ZLayer.derive[AuthRoutes]
}
