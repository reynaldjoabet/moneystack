package moneystack.service

import moneystack.auth.Passwords
import moneystack.config.AuthConfig
import moneystack.db.{AuditLog, PasswordResets, Users}
import moneystack.domain.*
import moneystack.external.Mailer

import zio.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.{Base64, HexFormat}

/** "Forgot my password": a one-time token is emailed to the account, and whoever presents it sets a new password. */
final class PasswordResetService(
    users: Users,
    resets: PasswordResets,
    mailer: Mailer,
    passwords: Passwords,
    audit: AuditLog,
    config: AuthConfig,
    background: Scope
) {

  private def send(email: Email, origin: AuditLog.Origin): UIO[Unit] =
    users.findByEmail(email).flatMap(ZIO.foreachDiscard(_) { u =>
      for {
        token <- PasswordResetService.newToken
        now   <- Clock.instant
        expires = now.plus(config.passwordResetTtl)
        created <- resets.create(u.id, PasswordResetService.hashOf(token), expires, now, config.passwordResetCooldown)
        skipped = Option.unless(created)("not sent: one was sent moments ago")
        _ <- audit.record(AuditLog.PasswordResetRequested, origin, None, Some(u.id), skipped)
        _ <- mailer.sendPasswordReset(u.email, token, expires).when(created)
      } yield ()
    })

  /**
   * Emails a reset token if `email` has an account. It answers at once and the same way either way, working in the
   * background, so neither the response nor its timing reveals whether the account exists. An account that was sent
   * one within the cooldown isn't sent another, so nobody can flood its inbox.
   */
  def request(email: Email, origin: AuditLog.Origin): UIO[Unit] =
    send(email, origin)
      .catchAllCause(cause => ZIO.logErrorCause("Password reset email not sent", cause))
      .forkIn(background)
      .unit

  /** Sets the password and revokes every token the user holds. `Left` says what was wrong, for the client. */
  def reset(token: String, newPassword: String): UIO[Either[String, User]] =
    Passwords.validate(newPassword) match {
      case Left(err) => ZIO.left(err)
      case Right(pw) =>
        val refused = "the reset link is invalid or has expired"
        Clock.instant.flatMap(resets.consume(PasswordResetService.hashOf(token), _)).flatMap {
          case None       => ZIO.left(refused)
          case Some(user) =>
            // Hashed after the token is used up, so no connection is held while hashing.
            passwords.hash(pw).flatMap(users.setPassword(user, _)).map(_.toRight(refused))
        }
    }
}

object PasswordResetService {

  private val random = new SecureRandom()

  /** 256 random bits, URL-safe, from SecureRandom: `zio.Random` can be predicted. */
  private val newToken: UIO[String] = ZIO.succeed {
    val bytes = new Array[Byte](32)
    random.nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
  }

  /** Tokens are long and random, so a plain hash is enough: there is nothing to brute-force, unlike a password. */
  def hashOf(token: String): String =
    HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(token.getBytes(UTF_8)))

  /** Emails still being sent when the layer is released are interrupted with it. */
  val layer: URLayer[Users & PasswordResets & Mailer & Passwords & AuditLog & AuthConfig, PasswordResetService] =
    ZLayer.scoped {
      for {
        scope <- ZIO.scope
        env   <- ZIO.environment[Users & PasswordResets & Mailer & Passwords & AuditLog & AuthConfig]
      } yield PasswordResetService(
        env.get[Users],
        env.get[PasswordResets],
        env.get[Mailer],
        env.get[Passwords],
        env.get[AuditLog],
        env.get[AuthConfig],
        scope
      )
    }
}
