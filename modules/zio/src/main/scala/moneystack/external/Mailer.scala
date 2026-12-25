package moneystack.external

import moneystack.domain.Email
import moneystack.platform.LogContext

import zio.*

import java.time.Instant

trait Mailer {

  /** Sends the account's owner a link carrying `token`, which sets a new password until `expiresAt`. */
  def sendPasswordReset(to: Email, token: String, expiresAt: Instant): UIO[Unit]
}

/**
 * Keeps the emails in memory instead of sending them, for development and tests. Unlike the cats app's sandbox it
 * doesn't log the token: a log line holding a live reset token would let anyone who reads the logs take the account.
 * Tests read it from `sent`.
 */
final class SandboxMailer(messages: Ref[List[SandboxMailer.Sent]]) extends Mailer {

  def sendPasswordReset(to: Email, token: String, expiresAt: Instant): UIO[Unit] =
    messages.update(SandboxMailer.Sent(to, token, expiresAt) :: _.take(SandboxMailer.Kept - 1)) *>
      (ZIO.logInfo("Password reset email kept in the sandbox, not sent") @@ LogContext.kv("expiresAt" -> expiresAt))

  /** Newest first. */
  def sent: UIO[List[SandboxMailer.Sent]] = messages.get
}

object SandboxMailer {

  final case class Sent(to: Email, token: String, expiresAt: Instant)

  /** Only the newest are kept, so a long-running development server doesn't grow. */
  inline val Kept = 100

  /** As a `Mailer` for the app, and as itself for tests that read what was sent. */
  val layer: ULayer[Mailer & SandboxMailer] =
    ZLayer.fromZIOEnvironment(Ref.make(List.empty[Sent]).map { ref =>
      val mailer = SandboxMailer(ref)
      ZEnvironment[Mailer, SandboxMailer](mailer, mailer)
    })
}
