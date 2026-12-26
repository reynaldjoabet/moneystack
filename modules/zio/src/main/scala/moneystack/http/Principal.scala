package moneystack.http

import moneystack.auth.Tokens
import moneystack.db.Users
import moneystack.domain.*
import moneystack.platform.{Auth, AuthFailure}

import zio.*
import zio.http.*

/**
 * Resolves the caller from an `Authorization: Bearer <token>` header. The user is looked up on every request, so a
 * deleted user or revoked tokens take effect at once rather than when the token expires.
 */
final class Principal(tokens: Tokens, users: Users) {

  /** The signed-in user, or `Unauthenticated` without a valid, unrevoked token for a user who still exists. */
  def user(req: Request): UIO[Either[AuthFailure, User]] =
    Principal.bearer(req) match {
      case None        => ZIO.left(AuthFailure.Unauthenticated)
      case Some(token) =>
        tokens.verify(token).flatMap {
          case None    => ZIO.left(AuthFailure.Unauthenticated)
          case Some(c) => users.find(c.user).map(_.filter(_.tokenVersion == c.version).toRight(AuthFailure.Unauthenticated))
        }
    }

  /** Callers who hold `role`; anyone else signed in is `Forbidden`. */
  def withRole(role: Role): Auth =
    req => user(req).map(_.flatMap(u => if (u.role == role) Right(u.id) else Left(AuthFailure.Forbidden)))

  /** Any signed-in caller, whatever their role (personal finance features). */
  val known: Auth = req => user(req).map(_.map(_.id))
}

object Principal {

  def bearer(req: Request): Option[String] =
    req.header(Header.Authorization).collect { case Header.Authorization.Bearer(token) => token.stringValue }

  val layer: URLayer[Tokens & Users, Principal] = ZLayer.derive[Principal]
}
